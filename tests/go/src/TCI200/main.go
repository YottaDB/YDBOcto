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

// Runs a query through rocto whose rows do not fit in the buffers of the network connection, reads the first row, and
// stops reading. So rocto blocks while it sends the rest. Then it creates the file "PROTOCOL.stalled", and waits for the
// file "PROTOCOL.resume" before it reads the other rows. PROTOCOL is the second argument, "simple" or "extended": the
// query protocol to use.

package main

import (
	"context"
	"fmt"
	"os"
	"time"

	"github.com/jackc/pgx/v5/pgconn"
	"github.com/jackc/pgx/v5/pgproto3"
)

func main() {
	ctx := context.Background()
	conn, err := pgconn.Connect(ctx, "host=127.0.0.1 port="+os.Args[1]+" user=ydb password=ydbrocks dbname=hello sslmode=disable")
	if err != nil {
		panic(err)
	}
	defer conn.Close(ctx)
	protocol := os.Args[2]
	// 216 rows of 100,000 characters
	query := "SELECT tciwide(a.firstName) FROM names a, names b, names c"

	frontend := conn.Frontend()
	if protocol == "simple" {
		frontend.Send(&pgproto3.Query{String: query})
	} else {
		frontend.Send(&pgproto3.Parse{Query: query})
		frontend.Send(&pgproto3.Bind{})
		frontend.Send(&pgproto3.Execute{})
		frontend.Send(&pgproto3.Sync{})
	}
	if err := frontend.Flush(); err != nil {
		panic(err)
	}
	rows := 0
	for {
		reply, err := frontend.Receive()
		if err != nil {
			panic(err)
		}
		switch message := reply.(type) {
		case *pgproto3.DataRow:
			rows++
			if rows == 1 {
				stall(protocol)
			}
		case *pgproto3.ErrorResponse:
			fmt.Printf("ERROR: %s (SQLSTATE %s)\n", message.Message, message.Code)
		case *pgproto3.ReadyForQuery:
			fmt.Printf("%s query protocol: %d rows\n", protocol, rows)
			return
		}
	}
}

// Creates the file "PROTOCOL.stalled", and waits for the file "PROTOCOL.resume"
func stall(protocol string) {
	if err := os.WriteFile(protocol+".stalled", nil, 0644); err != nil {
		panic(err)
	}
	for i := 0; i < 600; i++ {
		if _, err := os.Stat(protocol + ".resume"); err == nil {
			return
		}
		time.Sleep(100 * time.Millisecond)
	}
	fmt.Printf("TIMED OUT waiting for the file %s.resume\n", protocol)
}
