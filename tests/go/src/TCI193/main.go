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

// Prepares two statements on the table rt through rocto, and executes each. It binds "SELECT id" to the portal "held",
// with no Execute message yet. It does so in a transaction, as the portal would otherwise end at the Sync message. Then it
// creates the file "prepared", and waits for the file "recreated": meanwhile the table is dropped and created again with
// another column. Then it executes the portal "held", whose plan the DROP TABLE discarded after its Bind, which must fail.
// Then it executes each statement again. "SELECT *" now returns other columns, which its Bind must reject. "SELECT id"
// does not.

package main

import (
	"context"
	"fmt"
	"os"
	"strings"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

// Prepares "query" as the statement "name", and prints the names of its columns
func prepare(conn *pgconn.PgConn, name string, query string) {
	description, err := conn.Prepare(context.Background(), name, query, nil)
	if err != nil {
		fmt.Printf("Prepare %s\n  -> ERROR: %v\n", query, err)
		os.Exit(1)
	}
	columns := []string{}
	for _, field := range description.Fields {
		columns = append(columns, field.Name)
	}
	fmt.Printf("Prepare %s\n  -> columns [%s]\n", query, strings.Join(columns, ","))
}

// Executes the statement "name", and prints its rows, each as its values joined with "|"
func execute(conn *pgconn.PgConn, name string, description string) {
	result := conn.ExecPrepared(context.Background(), name, nil, nil, nil).Read()
	if result.Err != nil {
		fmt.Printf("%s\n  -> ERROR: %v\n", description, result.Err)
		return
	}
	rows := []string{}
	for _, row := range result.Rows {
		values := []string{}
		for _, value := range row {
			values = append(values, string(value))
		}
		rows = append(rows, strings.Join(values, "|"))
	}
	fmt.Printf("%s\n  -> [%s]\n", description, strings.Join(rows, " "))
}

// Runs BEGIN or COMMIT, which start and end a transaction
func run(conn *pgconn.PgConn, command string) {
	if _, err := conn.Exec(context.Background(), command).ReadAll(); err != nil {
		panic(err)
	}
}

// Sends "messages" followed by a Sync message, and reads the replies until ReadyForQuery. Prints the error of an
// ErrorResponse message. A portal bound in a transaction stays after the Sync, so a later exchange can execute it.
func exchange(conn *pgconn.PgConn, description string, messages ...pgproto3.FrontendMessage) {
	frontend := conn.Frontend()
	for _, message := range messages {
		frontend.Send(message)
	}
	frontend.Send(&pgproto3.Sync{})
	if err := frontend.Flush(); err != nil {
		panic(err)
	}
	for {
		reply, err := frontend.Receive()
		if err != nil {
			panic(err)
		}
		switch message := reply.(type) {
		case *pgproto3.ErrorResponse:
			fmt.Printf("%s\n  -> ERROR: %s (SQLSTATE %s)\n", description, message.Message, message.Code)
		case *pgproto3.BindComplete:
			fmt.Printf("%s\n  -> bound\n", description)
		case *pgproto3.ReadyForQuery:
			return
		}
	}
}

func main() {
	ctx := context.Background()
	conn, err := pgconn.Connect(ctx, "host=127.0.0.1 port="+os.Args[1]+" user=ydb password=ydbrocks dbname=hello sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer conn.Close(ctx)

	prepare(conn, "star", "SELECT * FROM rt ORDER BY id")
	prepare(conn, "ids", "SELECT id FROM rt ORDER BY id")
	fmt.Println("# Before DROP TABLE and CREATE TABLE")
	execute(conn, "star", "SELECT *")
	execute(conn, "ids", "SELECT id")
	run(conn, "BEGIN")
	exchange(conn, "Bind SELECT id to the portal held", &pgproto3.Bind{DestinationPortal: "held", PreparedStatement: "ids"})
	if err := os.WriteFile("prepared", nil, 0644); err != nil {
		panic(err)
	}
	for i := 0; ; i++ {
		if _, err := os.Stat("recreated"); err == nil {
			break
		}
		if i == 600 {
			fmt.Println("TIMED OUT waiting for the file recreated")
			return
		}
		time.Sleep(100 * time.Millisecond)
	}
	fmt.Println("# After DROP TABLE and CREATE TABLE with another column")
	exchange(conn, "Execute the portal held", &pgproto3.Execute{Portal: "held"})
	run(conn, "COMMIT")
	execute(conn, "star", "SELECT *")
	execute(conn, "ids", "SELECT id")
	execute(conn, "ids", "SELECT id, again")
}
