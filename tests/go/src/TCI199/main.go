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

// Executes a portal through rocto with a limit of 2 rows, which suspends it. Then it executes the portal again with the
// same limit, which must return the next 2 rows and suspend it again. Then it creates the file "suspended", and
// waits for the file "indexed": meanwhile a CREATE INDEX discards the plan of the portal. Then it executes the portal
// again, which must fail, and sends a Sync message. Then it binds the statement again, and executes it with no limit.
// Last, it binds the statement again, and executes it twice with a limit of 4 rows, which must return all 6 rows.
// Only a query that is not a plain SELECT, e.g. a UNION, can suspend. rocto adds a LIMIT to a plain SELECT instead.

package main

import (
	"context"
	"fmt"
	"os"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

// Sends "messages" and a Flush, as there is no Sync yet, and prints the replies until one that ends an Execute message:
// PortalSuspended, CommandComplete or ErrorResponse
func exchange(frontend *pgproto3.Frontend, description string, messages ...pgproto3.FrontendMessage) {
	fmt.Println(description)
	for _, message := range messages {
		frontend.Send(message)
	}
	frontend.Send(&pgproto3.Flush{})
	if err := frontend.Flush(); err != nil {
		panic(err)
	}
	for {
		reply, err := frontend.Receive()
		if err != nil {
			panic(err)
		}
		switch message := reply.(type) {
		case *pgproto3.DataRow:
			fmt.Printf("  -> row %s\n", message.Values[0])
		case *pgproto3.PortalSuspended:
			fmt.Println("  -> suspended")
			return
		case *pgproto3.CommandComplete:
			fmt.Printf("  -> %s\n", message.CommandTag)
			return
		case *pgproto3.ErrorResponse:
			fmt.Printf("  -> ERROR: %s (SQLSTATE %s)\n", message.Message, message.Code)
			return
		}
	}
}

// Sends a Sync message, and reads the replies until ReadyForQuery. Prints any further error.
func sync(frontend *pgproto3.Frontend) {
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
			fmt.Printf("  -> ERROR: %s (SQLSTATE %s)\n", message.Message, message.Code)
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
	if _, err := conn.Prepare(ctx, "union", "SELECT id FROM names UNION SELECT id FROM names", nil); err != nil {
		panic(err)
	}
	frontend := conn.Frontend()

	exchange(frontend, "Bind the portal held, and execute it with a limit of 2 rows",
		&pgproto3.Bind{DestinationPortal: "held", PreparedStatement: "union"},
		&pgproto3.Execute{Portal: "held", MaxRows: 2})
	exchange(frontend, "Execute the portal held again, for the next 2 rows", &pgproto3.Execute{Portal: "held", MaxRows: 2})
	if err := os.WriteFile("suspended", nil, 0644); err != nil {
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
	exchange(frontend, "Execute the portal held again, after the CREATE INDEX", &pgproto3.Execute{Portal: "held", MaxRows: 2})
	sync(frontend)
	exchange(frontend, "Bind the statement again, and execute it",
		&pgproto3.Bind{DestinationPortal: "held", PreparedStatement: "union"},
		&pgproto3.Execute{Portal: "held"})
	sync(frontend)
	exchange(frontend, "Bind the statement again, and execute it with a limit of 4 rows",
		&pgproto3.Bind{DestinationPortal: "held", PreparedStatement: "union"},
		&pgproto3.Execute{Portal: "held", MaxRows: 4})
	exchange(frontend, "Execute the portal held again, for the last 2 rows", &pgproto3.Execute{Portal: "held", MaxRows: 4})
	sync(frontend)
}
