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

// Prepares a statement through rocto while the test holds a CREATE INDEX build, then executes it twice once the build
// ended. Creates the file "step1" after the Parse, and waits for the file "go1" before the Executes, so that the test can
// end the build in between.

package main

import (
	"context"
	"fmt"
	"os"
	"strings"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
)

const query = "SELECT id FROM names WHERE firstName = $1 ORDER BY id"

// Executes the statement "name" with the value "value" of $1, and prints its rows
func execute(conn *pgconn.PgConn, name string, value string) {
	result := conn.ExecPrepared(context.Background(), name, [][]byte{[]byte(value)}, nil, nil).Read()
	if result.Err != nil {
		fmt.Printf("Execute %s with $1 = '%s'\n  -> ERROR: %v\n", name, value, result.Err)
		return
	}
	rows := []string{}
	for _, row := range result.Rows {
		rows = append(rows, string(row[0]))
	}
	fmt.Printf("Execute %s with $1 = '%s'\n  -> [%s]\n", name, value, strings.Join(rows, " "))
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

	if _, err := conn.Prepare(ctx, "byfirst", query, nil); err != nil {
		fmt.Printf("Prepare %s\n  -> ERROR: %v\n", query, err)
		os.Exit(1)
	}
	fmt.Printf("Prepare %s\n", query)
	step(1)
	execute(conn, "byfirst", "Zero")
	execute(conn, "byfirst", "Zero")
}
