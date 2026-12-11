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

// Prepares "upper(c) LIKE $1" on table lk through rocto, and executes it before and after a CREATE INDEX on upper(c).
// The test makes the index once it sees the file "executed", and creates the file "indexed" when done.
// Each execution binds the pattern again, so rocto plans the query again (the plan depends on the bound value).

package main

import (
	"database/sql"
	"fmt"
	"os"
	"time"

	_ "github.com/lib/pq"
)

func run(stmt *sql.Stmt, pattern string) {
	rows, err := stmt.Query(pattern)
	if err != nil {
		fmt.Printf("%s\n  -> ERROR: %v\n", pattern, err)
		return
	}
	defer rows.Close()
	fmt.Printf("%s:", pattern)
	for rows.Next() {
		var id int
		if err := rows.Scan(&id); err != nil {
			panic(err)
		}
		fmt.Printf(" %d", id)
	}
	fmt.Println()
}

func main() {
	db, err := sql.Open("postgres", "host=127.0.0.1 port="+os.Args[1]+" user=ydb password=ydbrocks dbname=hello sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer db.Close()
	// Use one connection, so that the statement is prepared once, on one rocto server
	db.SetMaxOpenConns(1)
	stmt, err := db.Prepare("SELECT id FROM lk WHERE upper(c) LIKE $1 ORDER BY id")
	if err != nil {
		fmt.Printf("Prepare\n  -> ERROR: %v\n", err)
		return
	}
	defer stmt.Close()
	fmt.Println("# Before CREATE INDEX")
	run(stmt, "SMI%")
	if err := os.WriteFile("executed", nil, 0644); err != nil {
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
	fmt.Println("# After CREATE INDEX, with the same prepared statement")
	run(stmt, "SMI%")
	run(stmt, "12%")
	run(stmt, "SMI%TH")
}
