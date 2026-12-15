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

// Runs queries through rocto with the extended query protocol (Parse, Bind, Execute), and prints their rows.
// rocto holds the shared DDL lock while it runs the query of an Execute message, so DDL waits for it (YDBOcto#1214).
// After each step, creates the file "step<n>" and waits for the file "go<n>", so that the test can act in between:
//   1. A query that the test holds while it runs CREATE INDEX
//   2. A query that fails with an M error
//   3. A query while another process holds the exclusive DDL lock
//   4. The same query once that process released the lock

package main

import (
	"context"
	"fmt"
	"os"
	"strings"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
)

// Runs "query" with the extended query protocol, and prints its rows, each as its values joined with "|"
func run(conn *pgconn.PgConn, query string) {
	result := conn.ExecParams(context.Background(), query, nil, nil, nil, nil).Read()
	if result.Err != nil {
		fmt.Printf("%s\n  -> ERROR: %v\n", query, result.Err)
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
	fmt.Printf("%s\n  -> [%s]\n", query, strings.Join(rows, " "))
}

// Creates the file "step<n>", and waits up to 60 s for the file "go<n>"
func step(n int) {
	if err := os.WriteFile(fmt.Sprintf("step%d", n), nil, 0644); err != nil {
		panic(err)
	}
	for i := 0; i < 600; i++ {
		if _, err := os.Stat(fmt.Sprintf("go%d", n)); err == nil {
			return
		}
		time.Sleep(100 * time.Millisecond)
	}
	fmt.Printf("TIMED OUT waiting for the file go%d\n", n)
	os.Exit(1)
}

func main() {
	ctx := context.Background()
	conn, err := pgconn.Connect(ctx, "host=127.0.0.1 port="+os.Args[1]+" user=ydb password=ydbrocks dbname=hello sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer conn.Close(ctx)

	run(conn, "SELECT id, tciwait(firstName) FROM names ORDER BY id")
	step(1)
	run(conn, "SELECT 1 / (id - id) FROM names")
	step(2)
	run(conn, "SELECT id FROM names WHERE id < 2 ORDER BY id")
	step(3)
	run(conn, "SELECT id FROM names WHERE id < 2 ORDER BY id")
}
