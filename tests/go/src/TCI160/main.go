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

// YDBOcto#141 : a statement prepared before a CREATE INDEX on its table is executed before and after it (see TCI160 in
// create_index_concurrency.bats.in). Each execution prints the ids of its rows or its error.
// The program creates the file "prepared" once the statement has run the first time. It then waits until the test creates
// the file "indexed", once CREATE INDEX is done, to run the statement again.
// Argument: the port of rocto.
package main

import (
	"database/sql"
	"fmt"
	"os"
	"time"

	_ "github.com/lib/pq"
)

func run(stmt *sql.Stmt, description string, firstName string) {
	rows, err := stmt.Query(firstName)
	if err != nil {
		fmt.Printf("%s\n  -> ERROR: %v\n", description, err)
		return
	}
	defer rows.Close()
	ids := ""
	for rows.Next() {
		var id string
		rows.Scan(&id)
		if ids != "" {
			ids += ","
		}
		ids += id
	}
	if err := rows.Err(); err != nil {
		fmt.Printf("%s\n  -> ERROR: %v\n", description, err)
		return
	}
	fmt.Printf("%s\n  -> [%s]\n", description, ids)
}

func main() {
	db, err := sql.Open("postgres", "host=127.0.0.1 port="+os.Args[1]+" user=ydb password=ydbrocks dbname=hello sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer db.Close()
	// Use one connection, so that the statement is prepared once, on one rocto server, and runs there each time
	db.SetMaxOpenConns(1)
	query := "SELECT id FROM names WHERE firstName = $1 ORDER BY id"
	stmt, err := db.Prepare(query)
	if err != nil {
		fmt.Printf("Prepare\n  -> ERROR: %v\n", err)
		return
	}
	defer stmt.Close()

	fmt.Println("# Before CREATE INDEX")
	run(stmt, "firstName = $1 bound to 'Zero'", "Zero")
	if err := os.WriteFile("prepared", nil, 0644); err != nil {
		panic(err)
	}
	for i := 0; ; i++ {
		if _, err := os.Stat("indexed"); err == nil {
			break
		}
		if i == 600 {
			fmt.Println("TIMED OUT waiting for the file indexed")
			return
		}
		time.Sleep(100 * time.Millisecond)
	}

	fmt.Println("# After CREATE INDEX, the statement prepared before it")
	run(stmt, "firstName = $1 bound to 'Zero'", "Zero")
	run(stmt, "firstName = $1 bound to 'Acid'", "Acid")

	fmt.Println("# After CREATE INDEX, the same statement prepared again")
	again, err := db.Prepare(query)
	if err != nil {
		fmt.Printf("Prepare\n  -> ERROR: %v\n", err)
		return
	}
	defer again.Close()
	run(again, "firstName = $1 bound to 'Zero'", "Zero")
}
