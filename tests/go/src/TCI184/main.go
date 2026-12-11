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

// YDBOcto#141 : a statement is prepared through rocto, which generates its plan, but is never executed (see TCI184 in
// create_index_concurrency.bats.in). So the plan never runs.
// The program creates the file "prepared" once the statement is prepared. It then waits until the test creates the file
// "done", and exits.
// Argument: the port of rocto.
package main

import (
	"database/sql"
	"fmt"
	"os"
	"time"

	_ "github.com/lib/pq"
)

func main() {
	db, err := sql.Open("postgres", "host=127.0.0.1 port="+os.Args[1]+" user=ydb password=ydbrocks dbname=hello sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer db.Close()
	// Use one connection, so that the statement is prepared once, on one rocto server
	db.SetMaxOpenConns(1)
	stmt, err := db.Prepare("SELECT id, lastName FROM names WHERE firstName = $1")
	if err != nil {
		fmt.Printf("Prepare\n  -> ERROR: %v\n", err)
		return
	}
	defer stmt.Close()
	fmt.Println("# Prepared, not executed")
	if err := os.WriteFile("prepared", nil, 0644); err != nil {
		panic(err)
	}
	for i := 0; ; i++ {
		if _, err := os.Stat("done"); err == nil {
			break
		}
		if i == 600 {
			fmt.Println("TIMED OUT waiting for the file done")
			return
		}
		time.Sleep(100 * time.Millisecond)
	}
}
