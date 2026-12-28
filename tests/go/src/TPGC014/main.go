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

// Sends messages that fail, and prints how many ErrorResponse messages arrive, and which place in the query each one marks.
// The subtest TPGC014 has the cases and what to expect of each. Arguments: port, user and database to connect to, and the
// case.
package main

import (
	"context"
	"fmt"
	"os"
	"strings"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

type failure struct {
	encoding string // The client_encoding, or "" for the default of the server
	query    string
	messages []pgproto3.FrontendMessage
}

func simple(encoding string, query string) failure {
	return failure{encoding, query, []pgproto3.FrontendMessage{&pgproto3.Query{String: query}}}
}

const inParse = "SELECT id FROM names WHERE nosuch = $1"

var cases = map[string]failure{
	"column":    simple("", "SELECT nosuch FROM names"),
	"syntax":    simple("", "SELECT id FROM names WHERE id = = 1"),
	"lines":     simple("", "SELECT id\nFROM names\nWHERE id = 1\n  AND nosuch = 2"),
	"spaces":    simple("", "\n\n  -- a comment\n  SELECT id, nosuch FROM names"),
	"second":    simple("", "SELECT 1;  SELECT nosuch FROM names"),
	"nospace":   simple("", "SELECT 1;SELECT nosuch FROM names"),
	"third":     simple("", "SELECT 1;\nSELECT 2; SELECT nosuch FROM names"),
	"multiline": simple("", "SELECT 1; SELECT id\nFROM names\nWHERE nosuch = 1"),
	"newline":   simple("", "SELECT 1;\n\n   SELECT nosuch FROM names"),
	"long":      simple("", "SELECT id, firstname, lastname, id, firstname, lastname, id, firstname, lastname, nosuch FROM names"),
	"end":       simple("", "SELECT id FROM"),
	"endstring": simple("", "SELECT id FROM names WHERE (firstname = 'a\nb'"),
	"string":    simple("", "SELECT id FROM names WHERE id = 'it''s\na' 'b'"),
	"utf8":      simple("UTF8", "SELECT '\u017c\u00f3\u0142\u0107', nosuch"),
	"ascii":     simple("SQL_ASCII", "SELECT '\u017c\u00f3\u0142\u0107', nosuch"),
	"parse":     {"", inParse, []pgproto3.FrontendMessage{&pgproto3.Parse{Query: inParse}, &pgproto3.Sync{}}},
	"statement": {"", "", []pgproto3.FrontendMessage{&pgproto3.Bind{PreparedStatement: "nosuch"}, &pgproto3.Sync{}}},
}

// Print the line of the query that has the position, and mark it, as psql does. The position counts characters from 1.
func showPosition(failure failure, position int) {
	before := string([]rune(failure.query)[:position-1])
	start := strings.LastIndex(before, "\n") + 1
	line, _, _ := strings.Cut(failure.query[start:], "\n")
	fmt.Printf("    position %d: %s\n", position, line)
	margin := len(fmt.Sprintf("    position %d: ", position)) + len([]rune(before[start:]))
	fmt.Printf("%s^\n", strings.Repeat(" ", margin))
}

func main() {
	failure := cases[os.Args[4]]
	config := "host=127.0.0.1 port=" + os.Args[1] + " user=" + os.Args[2] + " password=ydbrocks dbname=" + os.Args[3] + " sslmode=disable"
	if failure.encoding != "" {
		config += " client_encoding=" + failure.encoding
	}
	conn, err := pgconn.Connect(context.Background(), config)
	if err != nil {
		panic(err)
	}
	hijacked, err := conn.Hijack()
	if err != nil {
		panic(err)
	}
	for _, message := range failure.messages {
		hijacked.Frontend.Send(message)
	}
	if err := hijacked.Frontend.Flush(); err != nil {
		panic(err)
	}
	if failure.query != "" {
		fmt.Println("  query:")
		for _, line := range strings.Split(failure.query, "\n") {
			if line != "" {
				line = "    " + line
			}
			fmt.Println(line)
		}
	}

	responses := 0
	for {
		reply, err := hijacked.Frontend.Receive()
		if err != nil {
			panic(err)
		}
		if message, ok := reply.(*pgproto3.ErrorResponse); ok {
			// The text of the error is left out, as it differs between rocto and PostgreSQL
			responses++
			fmt.Printf("  ErrorResponse %d\n", responses)
			if message.Position > 0 {
				showPosition(failure, int(message.Position))
			} else {
				fmt.Println("    no position")
			}
		} else if _, ok := reply.(*pgproto3.ReadyForQuery); ok {
			return
		}
	}
}
