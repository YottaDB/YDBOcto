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

// Sends statements through rocto without reading the replies, until rocto blocks while it sends a reply. Then it creates
// the file "CASE.stalled", and waits for the file "CASE.resume" before it reads the replies. CASE is the second argument.
// It names the reply that rocto blocks on:
//   - complete: the CommandComplete message of an Execute that returns no rows
//   - show: the DataRow or CommandComplete message of an Execute of a SHOW
//   - description: the RowDescription message of a query sent with the simple query protocol
//   - error: the ErrorResponse message of a query that fails, sent with the simple query protocol
//   - parse_error: the ErrorResponse message of a Parse that fails
//   - ddl_error: the ErrorResponse message of a DROP INDEX that fails, while it holds the exclusive DDL lock

package main

import (
	"context"
	"fmt"
	"net"
	"os"
	"strings"
	"sync/atomic"
	"syscall"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

func main() {
	ctx := context.Background()
	config, err := pgconn.ParseConfig("host=127.0.0.1 port=" + os.Args[1] + " user=ydb password=ydbrocks dbname=hello sslmode=disable")
	check(err)
	// Use small network buffers in this client, so that they fill up soon. A small segment size makes Linux give rocto a
	// small send buffer too. Else that can hold megabytes, which takes over a minute to fill with CommandComplete messages.
	dialer := net.Dialer{Control: func(network, address string, c syscall.RawConn) error {
		return c.Control(func(fd uintptr) {
			syscall.SetsockoptInt(int(fd), syscall.IPPROTO_TCP, syscall.TCP_MAXSEG, 536)
			syscall.SetsockoptInt(int(fd), syscall.SOL_SOCKET, syscall.SO_RCVBUF, 4096)
			syscall.SetsockoptInt(int(fd), syscall.SOL_SOCKET, syscall.SO_SNDBUF, 4096)
		})
	}}
	config.DialFunc = dialer.DialContext
	pgConn, err := pgconn.ConnectConfig(ctx, config)
	check(err)
	hijacked, err := pgConn.Hijack()
	check(err)
	conn := hijacked.Conn
	defer conn.Close()

	// "first" is sent once, and "repeated" over and over. Each "repeated" gets one CommandComplete message, or if it fails,
	// one ErrorResponse message with the SQLSTATE "expectedError".
	var first, repeated []byte
	var expectedError string
	name := os.Args[2]
	// Makes a statement long, so that the few that Linux takes per second while rocto blocks do not look like progress below
	padding := "/* " + strings.Repeat("x", 1000) + " */"
	switch name {
	case "complete", "show":
		query := "SELECT id FROM names WHERE id < 0"
		if name == "show" {
			query = "SHOW DateStyle"
		}
		first = encode(&pgproto3.Parse{Query: query}, &pgproto3.Bind{})
		repeated = encode(&pgproto3.Execute{})
	case "description":
		// 50 columns with long names make the RowDescription far longer than the other replies, so rocto blocks on it
		columns := make([]string, 50)
		for i := range columns {
			columns[i] = fmt.Sprintf("id AS %s%d", strings.Repeat("c", 50), i)
		}
		repeated = encode(&pgproto3.Query{String: "SELECT " + strings.Join(columns, ", ") + " FROM names WHERE id < 0;"})
	case "error":
		expectedError = "42703" // Undefined column
		repeated = encode(&pgproto3.Query{String: "SELECT nosuchcolumn " + padding + " FROM names;"})
	case "parse_error":
		expectedError = "42703"
		repeated = encode(&pgproto3.Parse{Query: "SELECT nosuchcolumn " + padding + " FROM names"}, &pgproto3.Sync{})
	case "ddl_error":
		expectedError = "42704" // Undefined object
		repeated = encode(&pgproto3.Query{String: "DROP INDEX " + padding + " nosuchindex;"})
	}

	// Send until the main thread sets "stop"
	var sent atomic.Int64
	var stop atomic.Bool
	go func() {
		write(conn, first)
		for !stop.Load() {
			sent.Add(1) // Before the write, so that it is never less than the number of replies
			write(conn, repeated)
		}
		write(conn, encode(&pgproto3.Flush{})) // The cases "complete" and "show" send no Sync, so ask for the last replies
	}()

	// rocto reads no more messages while it blocks. Linux then still takes about 2 KB per second from this client, for the
	// receive buffer of rocto. While rocto does read, it takes far more. So rocto blocks once this client sent less than
	// 5 KB in each of 3 seconds.
	for last, slow := int64(0), 0; slow < 3; {
		time.Sleep(time.Second)
		now := sent.Load()
		if (now-last)*int64(len(repeated)) < 5000 {
			slow++
		} else {
			slow = 0
		}
		last = now
	}
	stall(name)
	stop.Store(true)

	// Read the replies until every statement completed, or got its error. This cannot count ReadyForQuery messages, as
	// rocto sends only one for several simple queries that wait to be read (YDBOcto#1227).
	frontend := pgproto3.NewFrontend(conn, conn)
	for completed := int64(0); completed < sent.Load(); {
		reply, err := frontend.Receive()
		check(err)
		switch message := reply.(type) {
		case *pgproto3.CommandComplete:
			completed++
		case *pgproto3.ErrorResponse:
			if expectedError != "" && message.Code == expectedError {
				completed++
			} else if expectedError == "" || message.Code != "XX000" {
				// For one failed query, rocto also sends ErrorResponse messages with SQLSTATE XX000 that show the query
				fmt.Printf("ERROR: %s (SQLSTATE %s)\n", message.Message, message.Code)
				return
			}
		}
	}
	if expectedError != "" {
		fmt.Printf("%s: every statement got its error\n", name)
	} else {
		fmt.Printf("%s: every statement completed\n", name)
	}
}

func check(err error) {
	if err != nil {
		panic(err)
	}
}

func encode(messages ...pgproto3.FrontendMessage) []byte {
	var buffer []byte
	var err error
	for _, message := range messages {
		buffer, err = message.Encode(buffer)
		check(err)
	}
	return buffer
}

func write(conn net.Conn, data []byte) {
	_, err := conn.Write(data)
	check(err)
}

// Creates the file "CASE.stalled", and waits for the file "CASE.resume"
func stall(name string) {
	check(os.WriteFile(name+".stalled", nil, 0644))
	for i := 0; i < 600; i++ {
		if _, err := os.Stat(name + ".resume"); err == nil {
			return
		}
		time.Sleep(100 * time.Millisecond)
	}
	fmt.Printf("TIMED OUT waiting for the file %s.resume\n", name)
}
