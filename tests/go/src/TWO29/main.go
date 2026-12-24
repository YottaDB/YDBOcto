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

// Compares a column with the cast of a bind parameter ($1), sent with Parse and Bind messages. Each query prints the ids
// of its rows, and the ids it should give. The table TWO29 has the rows (1, 1949-12-31, Ann), (2, 1950-01-01, Bob) and
// (3, NULL, NULL).
// Arguments: port, user and database to connect to.
package main

import (
	"database/sql"
	"fmt"
	"os"

	_ "github.com/lib/pq"
)

func run(db *sql.DB, condition string, expected string, arg interface{}) {
	fmt.Printf("%s, $1 = %v: ", condition, arg)
	rows, err := db.Query("SELECT id FROM TWO29 WHERE "+condition, arg)
	if err != nil {
		fmt.Printf("ERROR: %v\n", err)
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
	if err = rows.Err(); err != nil {
		fmt.Printf("ERROR: %v\n", err)
		return
	}
	fmt.Printf("[%s], expected [%s]\n", ids, expected)
}

func main() {
	db, err := sql.Open("postgres", "host=127.0.0.1 port="+os.Args[1]+" user="+os.Args[2]+" password=ydbrocks dbname="+os.Args[3]+" sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer db.Close()

	// A DATE column, with two values that run the same plan, then NULL, which no row matches
	run(db, "dob = $1::date", "2", "1950-01-01")
	run(db, "dob = $1::date", "1", "1949-12-31")
	run(db, "dob = $1::date", "", nil)
	// A range on it
	run(db, "dob <= $1::date", "1,2", "1950-01-01")
	run(db, "dob <= $1::date", "", nil)
	// The key column
	run(db, "id = $1::integer", "2", "2")
	run(db, "id = $1::integer", "", nil)
	// A VARCHAR column
	run(db, "name = $1::varchar", "1", "Ann")
	run(db, "name = $1::varchar", "", nil)
}
