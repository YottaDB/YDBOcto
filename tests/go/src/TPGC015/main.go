//////////////////////////////////////////////////////////////////
//								//
// Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	//
// All rights reserved.						//
//								//
//	This source code contains the intellectual property	//
//	of its copyright holder(s), and is made available	//
//	under a license.  If you do not know the terms of	//
//	the license, please stop and do not read further.	//
//								//
//////////////////////////////////////////////////////////////////

// YDBOcto#1238 : Send queries to a server in packets that do not match the messages, and print the values that it returns.
// The subtests TPGC015, TPGC016 and TPGC021 have the cases and what to expect of each. Arguments: port, user and database to
// connect to, the case, and optionally the "sslmode".
package main

import (
	"context"
	"encoding/binary"
	"fmt"
	"io"
	"net"
	"os"
	"strings"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

// Return a protocol message. A type of "" is for the first message of a connection, which has none.
func message(kind string, body string) string {
	length := make([]byte, 4)
	binary.BigEndian.PutUint32(length, uint32(len(body)+4))
	return kind + string(length) + body
}

func query(sql string) string { return message("Q", sql+"\x00") }

// Return the queries "SELECT 1" up to "SELECT count"
func numbers(count int) string {
	queries := ""
	for i := 1; i <= count; i++ {
		queries += query(fmt.Sprintf("SELECT %d", i))
	}
	return queries
}

// Two queries with a string that is longer than the 8 KiB that rocto buffers, each with a small query before and after it
func large() string {
	return query("SELECT 1") + query("SELECT '"+strings.Repeat("abcdefghij", 2000)+"'") + query("SELECT 2") +
		query("SELECT '"+strings.Repeat("klmnopqrst", 5000)+"'") + query("SELECT 3")
}

// Print the values of the next "count" requests
func showValues(conn *pgconn.HijackedConn, count int) error {
	values := []string{}
	for count > 0 {
		conn.Conn.SetReadDeadline(time.Now().Add(60 * time.Second))
		reply, err := conn.Frontend.Receive()
		if err != nil {
			return err
		}
		switch reply := reply.(type) {
		case *pgproto3.DataRow:
			value := string(reply.Values[0])
			if len(value) > 100 {
				same := value == strings.Repeat(value[:10], len(value)/10)
				value = fmt.Sprintf("(%s... of %d characters, all right: %t)", value[:10], len(value), same)
			}
			values = append(values, value)
		case *pgproto3.ErrorResponse:
			values = append(values, "ERROR: "+reply.Message)
		case *pgproto3.ReadyForQuery:
			count--
		}
	}
	fmt.Printf("  values: %s\n", strings.Join(values, " "))
	return nil
}

// Send a query with many rows, and cancel it while the server waits because no row is read. Then check all that arrives.
func cancelWhileSending(conn *pgconn.HijackedConn, address string) error {
	text := strings.Repeat("abcdefghij", 200)
	const columns = 5 // Each row has 5 of the 6 ids of the table, so there are 6 ** 5 rows, of 2000 characters each
	names, ids := []string{}, []string{}
	for i := 0; i < columns; i++ {
		alias := string(rune('a' + i))
		names, ids = append(names, "names "+alias), append(ids, alias+".id")
	}
	sql := "SELECT '" + text + "', " + strings.Join(ids, ", ") + " FROM " + strings.Join(names, ", ")
	if _, err := conn.Conn.Write([]byte(query(sql))); err != nil {
		return err
	}
	// Read the first message. Then the server sends rows until the buffers of the connection are full.
	conn.Conn.SetReadDeadline(time.Now().Add(60 * time.Second))
	if _, err := conn.Frontend.Receive(); err != nil {
		return err
	}
	time.Sleep(2 * time.Second)
	for i := 0; i < 3; i++ {
		cancel, err := net.Dial("tcp", address)
		if err != nil {
			return err
		}
		request := make([]byte, 8)
		binary.BigEndian.PutUint32(request, 80877102) // CancelRequest: 1234 and 5678
		binary.BigEndian.PutUint32(request[4:], conn.PID)
		if _, err := cancel.Write([]byte(message("", string(request)+string(conn.SecretKey)))); err != nil {
			return err
		}
		io.ReadAll(cancel) // The server closes this connection when it has sent the signal
		cancel.Close()
		time.Sleep(200 * time.Millisecond)
	}

	// The rows count up, with the ids as digits
	rows, inOrder := 0, true
	for {
		reply, err := conn.Frontend.Receive()
		if err != nil {
			fmt.Printf("  the first rows are complete: %t\n", inOrder && rows > 0)
			return err
		}
		switch reply := reply.(type) {
		case *pgproto3.DataRow:
			number := 0
			for _, id := range reply.Values[1:] {
				number = 6*number + int(id[0]-'0')
			}
			inOrder = inOrder && number == rows && string(reply.Values[0]) == text
			rows++
		case *pgproto3.ReadyForQuery:
			fmt.Printf("  no row is missing or damaged: %t\n  ends with ReadyForQuery: true\n", inOrder && rows > 0)
			return nil
		}
	}
}

func run(conn *pgconn.HijackedConn, name string, address string) error {
	switch name {
	case "together":
		if _, err := conn.Conn.Write([]byte(numbers(50))); err != nil {
			return err
		}
		return showValues(conn, 50)
	case "pieces":
		for _, piece := range []byte(numbers(3)) {
			if _, err := conn.Conn.Write([]byte{piece}); err != nil {
				return err
			}
			time.Sleep(2 * time.Millisecond) // So that each byte arrives on its own
		}
		return showValues(conn, 3)
	case "large":
		if _, err := conn.Conn.Write([]byte(large())); err != nil {
			return err
		}
		return showValues(conn, 5)
	case "cancel":
		return cancelWhileSending(conn, address)
	}
	return fmt.Errorf("unknown case %s", name)
}

// Ask for TLS, and send the login without TLS in the same packet. Print what the server returns.
func loginBeforeTLS(address string, user string, database string) error {
	conn, err := net.Dial("tcp", address)
	if err != nil {
		return err
	}
	defer conn.Close()
	request := message("", "\x04\xd2\x16\x2f") // SSLRequest: 1234 and 5679
	login := message("", "\x00\x03\x00\x00user\x00"+user+"\x00database\x00"+database+"\x00\x00")
	if _, err := conn.Write([]byte(request + login)); err != nil {
		return err
	}
	conn.SetReadDeadline(time.Now().Add(20 * time.Second))
	answer := make([]byte, 1)
	if _, err := io.ReadFull(conn, answer); err != nil {
		return err
	}
	fmt.Printf("  answer to the TLS request: %s\n", answer)
	rest, err := io.ReadAll(conn)
	// "R" is the type of the message that asks for the password
	fmt.Printf("  asks for the password without TLS: %t\n", strings.HasPrefix(string(rest), "R"))
	timeout, ok := err.(net.Error)
	fmt.Printf("  ends the connection: %t\n", !(ok && timeout.Timeout()))
	return nil
}

func main() {
	port, user, database, name, sslmode := os.Args[1], os.Args[2], os.Args[3], os.Args[4], "disable"
	if len(os.Args) > 5 {
		sslmode = os.Args[5]
	}
	var err error
	if name == "early" {
		err = loginBeforeTLS("127.0.0.1:"+port, user, database)
	} else {
		var conn *pgconn.PgConn
		conn, err = pgconn.Connect(context.Background(), "host=127.0.0.1 port="+port+" user="+user+
			" password=ydbrocks dbname="+database+" sslmode="+sslmode)
		if err != nil {
			panic(err)
		}
		var hijacked *pgconn.HijackedConn
		hijacked, err = conn.Hijack()
		if err == nil {
			err = run(hijacked, name, "127.0.0.1:"+port)
		}
	}
	if err != nil {
		fmt.Printf("  ERROR: %v\n", err)
	}
}
