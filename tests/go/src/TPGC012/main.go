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

// YDBOcto#1227 : Send protocol messages to a server, and print what was sent and the types of all replies. The subtests
// TPGC012 and TPGC017 to TPGC020 have the cases and what to expect of each. Arguments: port, user and database to connect to, and
// the case.
package main

import (
	"context"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"net"
	"os"
	"strings"
	"syscall"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

// Long enough for the server to handle what it got so far, and to look for more input
const pause = 200 * time.Millisecond

// A protocol message, and how to show it in the output
type message struct {
	text  string
	bytes string
}

func newMessage(text string, kind string, body string) message {
	length := make([]byte, 4)
	binary.BigEndian.PutUint32(length, uint32(len(body)+4))
	return message{text, kind + string(length) + body}
}

func query(sql string) message { return newMessage("Query '"+sql+"'", "Q", sql+"\x00") }

func parse(name string, sql string) message {
	return newMessage("Parse '"+sql+"' as statement '"+name+"'", "P", name+"\x00"+sql+"\x00"+"\x00\x00")
}

func describePortal(portal string) message {
	return newMessage("Describe portal '"+portal+"'", "D", "P"+portal+"\x00")
}

// Bind the prepared statement "name" to the unnamed portal, without parameters
func bind(name string) message {
	return newMessage("Bind statement '"+name+"'", "B", "\x00"+name+"\x00"+"\x00\x00"+"\x00\x00"+"\x00\x00")
}

var execute = newMessage("Execute", "E", "\x00"+"\x00\x00\x00\x00")
var sync = newMessage("Sync", "S", "")

func closeStatement(name string) message {
	return newMessage("Close statement '"+name+"'", "C", "S"+name+"\x00")
}

func closeNamed(portal string) message {
	return newMessage("Close portal '"+portal+"'", "C", "P"+portal+"\x00")
}

// Returns 6 rows, with the ids 0 to 5
const ids = "SELECT id FROM names ORDER BY id"

var closePortal = newMessage("Close portal ''", "C", "P\x00")

// Bind the prepared statement "s" to the portal "portal", without parameters
func bindPortal(portal string) message {
	return newMessage("Bind portal '"+portal+"'", "B", portal+"\x00"+"s\x00"+"\x00\x00"+"\x00\x00"+"\x00\x00")
}

// A portal name that is longer than the 1024 bytes that rocto first allocates for it
var longName = strings.Repeat("n", 3000)

// Show that name in a short form
func shorten(long message) message {
	return message{strings.ReplaceAll(long.text, longName, "<name of 3000 characters>"), long.bytes}
}

// Send the messages "count" times
func repeat(count int, messages ...message) []message {
	texts, bytes := []string{}, ""
	for _, message := range messages {
		texts = append(texts, message.text)
		bytes += message.bytes
	}
	return []message{{fmt.Sprintf("%d times: %s", count, strings.Join(texts, ", ")), strings.Repeat(bytes, count)}}
}

// Execute the portal "portal" with a limit of "limit" rows, or with no limit if it is 0
func executePortal(portal string, limit uint32) message {
	body := binary.BigEndian.AppendUint32([]byte(portal+"\x00"), limit)
	return newMessage(fmt.Sprintf("Execute portal '%s', limit %d", portal, limit), "E", string(body))
}

// Call the function with the OID 0, without arguments. No such function exists.
var functionCall = newMessage("FunctionCall of a function that does not exist", "F", "\x00\x00\x00\x00"+"\x00\x00"+"\x00\x00"+"\x00\x00")

// The start of a message that claims to have "length" bytes. The rest is never sent.
func start(kind string, length uint32) message {
	bytes := binary.BigEndian.AppendUint32([]byte(kind), length)
	return message{fmt.Sprintf("the start of a message of type '%s' with the length %d", kind, length), string(bytes)}
}

// The messages of each inner list are sent together, and there is a pause after each list
var cases = map[string][][]message{
	"queries": {{query("SELECT 1"), query("SELECT 2"), query("SELECT 3")}},
	"extended": {{parse("", "SELECT 1"), bind(""), execute, sync, parse("", "SELECT 2"), bind(""), execute, sync,
		parse("", "SELECT 3"), bind(""), execute, sync}},
	"prepared": {{parse("s", "SELECT 1"), sync}, {bind("s")}, {execute}, {sync}},
	"syncs":    {{sync, sync}},
	"malformed": {{newMessage("Query 'SELECT 1' without the null terminator at its end", "Q", "SELECT 1"),
		query("SELECT 2")}},
	"function": {{functionCall}},
	"copy":     {{newMessage("CopyDone, without a COPY", "c", ""), query("SELECT 1")}},
	"unknown":  {{newMessage("a message of the unknown type 'z'", "z", ""), query("SELECT 1")}},
	"closestatement": {{parse("s", "SELECT 1"), closeStatement("s"), sync}, {bind("s"), sync},
		{parse("s", "SELECT 2"), bind("s"), execute, sync}},
	"closeportal":   {{parse("s", "SELECT 1"), bind("s"), closePortal, execute, sync}, {bind("s"), execute, sync}},
	"closedescribe": {{parse("s", "SELECT 1"), bind("s"), closePortal, describePortal(""), execute, sync}},
	"closeparent":   {{parse("s", "SELECT 1"), bind("s"), closeStatement("s"), execute, sync}},
	"closeunknown":  {{closeStatement("nosuch"), closePortal, sync}},
	"closeskipped":  {{bind("nosuch"), closePortal, sync}},
	"rowssync": {{query("BEGIN"), parse("s", ids), bindPortal("p"), executePortal("p", 4), sync}, {executePortal("p", 1), sync},
		{executePortal("p", 4), sync}, {query("COMMIT")}},
	"rowslimit": {{parse("s", ids+" LIMIT 3"), bindPortal("p"), executePortal("p", 2), executePortal("p", 2), sync}},
	"rowsexact": {{parse("s", ids), bindPortal("p"), executePortal("p", 6), executePortal("p", 6), sync}},
	"rowsrest":  {{parse("s", ids), bindPortal("p"), executePortal("p", 4), executePortal("p", 0), executePortal("p", 0), sync}},
	"rowstwo": {{parse("s", ids), bindPortal("p"), bindPortal("q"), executePortal("p", 2), executePortal("q", 3),
		executePortal("p", 2), executePortal("q", 3), executePortal("p", 0), sync}},
	"rowsbind": {{parse("s", ids), bindPortal("p"), executePortal("p", 2), executePortal("p", 2), closeNamed("p"),
		bindPortal("p"), executePortal("p", 3), sync}},
	"rowscommit": {{query("BEGIN"), parse("s", ids), bindPortal("p"), executePortal("p", 2), executePortal("p", 2), sync},
		{query("COMMIT")}, {query("BEGIN"), bindPortal(""), bindPortal("p"), executePortal("p", 2), executePortal("p", 2),
			executePortal("", 1), executePortal("", 1), sync}, {parse("c", "COMMIT"), bind("c"), execute, sync}},
	"rowsaftercommit": {{query("BEGIN"), parse("s", ids), bindPortal("p"), executePortal("p", 2), sync}, {query("COMMIT")},
		{executePortal("p", 2), sync}},
	"rowsnobegin": {{parse("s", ids), bindPortal("p"), executePortal("p", 2), sync}, {executePortal("p", 2), sync},
		{bindPortal(""), executePortal("", 2), sync}, {executePortal("", 2), sync}},
	"rowsquery": {{parse("s", ids), bindPortal("p"), executePortal("p", 2), query("SELECT 7")}, {executePortal("p", 2), sync}},
	"rowsprepared": {{parse("b", "BEGIN"), parse("c", "COMMIT"), parse("s", ids), sync},
		{bind("b"), executePortal("", 0), bindPortal("p"), executePortal("p", 2), sync}, {executePortal("p", 2), sync},
		{bind("c"), executePortal("", 0), sync}, {executePortal("p", 2), sync},
		{bind("b"), executePortal("", 0), bindPortal("p"), executePortal("p", 2), sync}, {executePortal("p", 2), sync},
		{bind("c"), executePortal("", 0), sync}},
	"rowsunion": {{parse("s", "SELECT id FROM names WHERE id > 100 UNION SELECT id FROM names WHERE id > 3 ORDER BY id"),
		bindPortal(""), executePortal("", 1), executePortal("", 3), sync}},
	"rowslongname": {{query("BEGIN"), parse("s", ids), bindPortal("a"), shorten(bindPortal(longName)), bindPortal("z"),
		executePortal("a", 1), executePortal("a", 1), shorten(executePortal(longName, 2)), shorten(executePortal(longName, 2)),
		executePortal("z", 3), executePortal("z", 1), sync}, {query("COMMIT")}},
	"rowsdeleted": {{parse("s", ids), bindPortal("p"), bindPortal(""), executePortal("p", 4), executePortal("", 4),
		parse("d", "DELETE FROM names WHERE id > 1"),
		newMessage("Bind statement 'd' to portal 'd'", "B", "d\x00d\x00"+"\x00\x00"+"\x00\x00"+"\x00\x00"),
		executePortal("d", 0), executePortal("p", 0), executePortal("", 0), sync}},
	"goneclose":     {repeat(10000, closePortal)},
	"goneflush":     {repeat(1000, closePortal, newMessage("Flush", "H", ""))},
	"closeempty":    {{newMessage("Close without a body", "C", ""), sync}},
	"describeempty": {{newMessage("Describe without a body", "D", ""), sync}},
	"toolong":       {{start("Q", 0x7fffffff)}},
	"tooshort":      {{start("Q", 3)}},
}

// Send the messages of a case, and print them, and then the types of the replies, with a new line after each ReadyForQuery
// If "values" is true, also print the value of each row, and the command tag.
// If "disconnect" is true, end the connection after the first list instead, without reading any reply.
func run(conn *pgconn.HijackedConn, writes [][]message, values bool, disconnect bool) error {
	conn.Conn.SetDeadline(time.Now().Add(60 * time.Second))
	for i, messages := range writes {
		texts, bytes := []string{}, ""
		for _, message := range messages {
			texts = append(texts, message.text)
			bytes += message.bytes
		}
		if i > 0 {
			fmt.Println("  (pause)")
		}
		fmt.Printf("  sent:     %s\n", strings.Join(texts, "\n            "))
		if _, err := conn.Conn.Write([]byte(bytes)); err != nil {
			return err
		}
		if disconnect {
			fmt.Println("  Then the client disconnects, without reading any reply")
			return conn.Conn.Close()
		}
		time.Sleep(pause)
	}

	// The reply to one more query marks the end of the replies to print. So this shows missing and extra replies too.
	// This can fail if the server ended the connection. The loop below then shows that.
	conn.Conn.Write([]byte(query("SELECT 'end'").bytes))
	replies := []string{}
	for {
		reply, err := conn.Frontend.Receive()
		if errors.Is(err, io.ErrUnexpectedEOF) || errors.Is(err, io.EOF) || errors.Is(err, syscall.ECONNRESET) {
			replies = append(replies, "(end of the connection)", "")
			break
		} else if err != nil {
			return err
		}
		if _, ok := reply.(*pgproto3.NoticeResponse); ok {
			continue // Rocto sends its log messages as notices, depending on its verbosity
		}
		if row, ok := reply.(*pgproto3.DataRow); ok && string(row.Values[0]) == "end" {
			break
		}
		text := strings.TrimPrefix(fmt.Sprintf("%T", reply), "*pgproto3.")
		if row, ok := reply.(*pgproto3.DataRow); ok && values {
			text += "(" + string(row.Values[0]) + ")"
		} else if complete, ok := reply.(*pgproto3.CommandComplete); ok && values {
			text += "(" + string(complete.CommandTag) + ")"
		}
		replies = append(replies, text)
	}
	replies = replies[:len(replies)-1] // The RowDescription of the last query, or the empty string from above
	text := strings.Join(replies, " ")
	fmt.Printf("  received: %s\n", strings.ReplaceAll(text, "ReadyForQuery ", "ReadyForQuery\n            "))
	return nil
}

// Use the pipeline mode of pgx: send three queries, each with its own Sync, before reading any reply
func runPipeline(conn *pgconn.PgConn) error {
	ctx, cancel := context.WithTimeout(context.Background(), 60*time.Second)
	defer cancel()
	pipeline := conn.StartPipeline(ctx)
	for _, sql := range []string{"SELECT 1", "SELECT 2", "SELECT 3"} {
		fmt.Printf("  sent:     '%s' and a Sync\n", sql)
		pipeline.SendQueryParams(sql, nil, nil, nil, nil)
		pipeline.SendPipelineSync()
	}
	if err := pipeline.Flush(); err != nil {
		return err
	}
	for syncs := 0; syncs < 3; {
		results, err := pipeline.GetResults()
		if err != nil {
			return err
		}
		switch result := results.(type) {
		case *pgconn.ResultReader:
			fmt.Printf("  received: value %s\n", result.Read().Rows[0][0])
		case *pgconn.PipelineSync:
			fmt.Println("  received: end of the Sync")
			syncs++
		default:
			return fmt.Errorf("unexpected %T", results)
		}
	}
	return pipeline.Close()
}

// Send an invalid length before the login is done. "inPassword" says where: in the password message, or in the startup message.
func runLogin(address string, inPassword bool, length uint32) error {
	conn, err := net.Dial("tcp", address)
	if err != nil {
		return err
	}
	defer conn.Close()
	conn.SetDeadline(time.Now().Add(10 * time.Second))

	const version = "\x00\x03\x00\x00"
	if inPassword {
		startup := newMessage("", "", version+"user\x00ydb\x00\x00")
		if _, err = conn.Write([]byte(startup.bytes)); err != nil {
			return err
		}
		// Wait for the request for an MD5 password: type, length, kind and salt
		if _, err = io.ReadFull(conn, make([]byte, 13)); err != nil {
			return err
		}
		fmt.Printf("  sent:     a valid startup message, and then %s\n", start("p", length).text)
		_, err = conn.Write([]byte(start("p", length).bytes))
	} else {
		fmt.Printf("  sent:     the start of a startup message with the length %d\n", length)
		_, err = conn.Write([]byte(start("", length).bytes + version))
	}
	if err != nil {
		return err
	}

	replies, err := io.ReadAll(conn)
	if errors.Is(err, os.ErrDeadlineExceeded) {
		fmt.Println("  received: nothing, and rocto still waits for the rest of the message")
	} else if (err == nil || errors.Is(err, syscall.ECONNRESET)) && len(replies) == 0 {
		fmt.Println("  received: (end of the connection)")
	} else {
		return fmt.Errorf("unexpected reply %q, %v", replies, err)
	}
	return nil
}

func main() {
	if strings.HasPrefix(os.Args[4], "login") {
		logins := map[string]struct {
			inPassword bool
			length     uint32
		}{"loginpassword": {true, 0x7fffffff}, "loginstartup": {false, 0x7fffffff}, "loginnegative": {false, 0x80000000}}
		login := logins[os.Args[4]]
		if err := runLogin("127.0.0.1:"+os.Args[1], login.inPassword, login.length); err != nil {
			fmt.Printf("  ERROR: %v\n", err)
		}
		return
	}
	conn, err := pgconn.Connect(context.Background(), "host=127.0.0.1 port="+os.Args[1]+" user="+os.Args[2]+
		" password=ydbrocks dbname="+os.Args[3]+" sslmode=disable")
	if err != nil {
		panic(err)
	}
	if os.Args[4] == "pipeline" {
		err = runPipeline(conn)
	} else {
		var hijacked *pgconn.HijackedConn
		if hijacked, err = conn.Hijack(); err == nil {
			err = run(hijacked, cases[os.Args[4]], strings.HasPrefix(os.Args[4], "rows"),
				strings.HasPrefix(os.Args[4], "gone"))
		}
	}
	if err != nil {
		fmt.Printf("  ERROR: %v\n", err)
	}
}
