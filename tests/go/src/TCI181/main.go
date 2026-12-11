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

// YDBOcto#141 : a statement prepared through rocto is executed during an automatic index build of another process (see
// TCI181 in create_index_concurrency.bats.in). Each execution prints the ids of its rows or its error.
// The program creates the file "prepared" once the statement has run the first time. It then waits until the test creates
// the file "held", once the other process holds its build, to run the statement again.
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
	stmt, err := db.Prepare("SELECT id FROM names WHERE firstName = $1 ORDER BY id")
	if err != nil {
		fmt.Printf("Prepare\n  -> ERROR: %v\n", err)
		return
	}
	defer stmt.Close()

	fmt.Println("# Before the build, which this execution starts")
	run(stmt, "firstName = $1 bound to 'Zero'", "Zero")
	if err := os.WriteFile("prepared", nil, 0644); err != nil {
		panic(err)
	}
	for i := 0; ; i++ {
		if _, err := os.Stat("held"); err == nil {
			break
		}
		if i == 600 {
			fmt.Println("TIMED OUT waiting for the file held")
			return
		}
		time.Sleep(100 * time.Millisecond)
	}

	fmt.Println("# During the build of another process")
	run(stmt, "firstName = $1 bound to 'Zero'", "Zero")
}
