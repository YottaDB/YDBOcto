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

// YDBOcto#1238 : Send protocol messages to a server, and print what arrives after each step, and in how many TCP packets.
// The subtest TPGC013 has the cases and what to expect of each. Arguments: port, user and database to connect to, and the
// case.
package main

import (
	"context"
	"encoding/binary"
	"errors"
	"fmt"
	"net"
	"os"
	"strings"
	"syscall"
	"time"
	"unsafe"

	"github.com/jackc/pgx/v5/pgconn"
)

// No more replies come if none arrives for this long
const silence = 500 * time.Millisecond

// A protocol message, and how to show it in the output
type message struct {
	text  string
	bytes string
}

func newMessage(text string, kind string, body string) message {
	length := make([]byte, 4)
	binary.BigEndian.PutUint32(length, uint32(len(body)+4))
	return message{text, kind + string(length) + body}
}

func query(sql string) message { return newMessage("Query '"+sql+"'", "Q", sql+"\x00") }

func parse(name string, sql string) message {
	return newMessage("Parse '"+sql+"' as statement '"+name+"'", "P", name+"\x00"+sql+"\x00"+"\x00\x00")
}

// Bind the prepared statement "name" to the unnamed portal, without parameters
func bind(name string) message {
	return newMessage("Bind statement '"+name+"'", "B", "\x00"+name+"\x00"+"\x00\x00"+"\x00\x00"+"\x00\x00")
}

// Bind the unnamed statement with one value. The error for it does not depend on the text of a query.
var bindTooMany = newMessage("Bind statement '' with a value, although the query has no parameters", "B",
	"\x00"+"\x00"+"\x00\x00"+"\x00\x01"+"\x00\x00\x00\x01"+"7"+"\x00\x00")

var execute = newMessage("Execute", "E", "\x00"+"\x00\x00\x00\x00")
var sync = newMessage("Sync", "S", "")

var describe = newMessage("Describe", "D", "P\x00")
var flush = newMessage("Flush", "H", "")

// Send these messages together. Then wait for replies, unless none are expected.
type step struct {
	messages    []message
	wantReplies bool
}

const all = "SELECT id FROM names"

// 6 ** 4 = 1296 rows of 4 columns each: more than the 8 KiB that rocto buffers
const large = "SELECT a.id, b.id, c.id, d.id FROM names a, names b, names c, names d"

var cases = map[string][]step{
	"simple":   {{[]message{query(all)}, true}},
	"extended": {{[]message{parse("", all), bind(""), describe, execute, sync}, true}},
	"flush": {{[]message{parse("", "SELECT 1"), bind(""), describe, flush}, true},
		{[]message{execute, flush}, true}, {[]message{sync}, true}},
	"noflush": {{[]message{parse("", "SELECT 1"), bind("")}, false}, {[]message{execute, sync}, true}},
	"error":   {{[]message{parse("", "SELECT 1"), bindTooMany}, true}, {[]message{execute, flush}, false}, {[]message{sync}, true}},
	"large":   {{[]message{query(large)}, true}},
}

// Return how many TCP packets with data this connection has received: tcpi_data_segs_in of struct tcp_info in linux/tcp.h
func packets(conn net.Conn) uint32 {
	var info [256]byte
	length := uint32(len(info))
	raw, err := conn.(*net.TCPConn).SyscallConn()
	if err != nil {
		panic(err)
	}
	raw.Control(func(fd uintptr) {
		syscall.Syscall6(syscall.SYS_GETSOCKOPT, fd, syscall.IPPROTO_TCP, syscall.TCP_INFO,
			uintptr(unsafe.Pointer(&info[0])), uintptr(unsafe.Pointer(&length)), 0)
	})
	return *(*uint32)(unsafe.Pointer(&info[152]))
}

// Run the steps of a case. Print the types of the replies to each step, with a count for rows.
func run(conn *pgconn.HijackedConn, steps []step) error {
	for _, step := range steps {
		texts, bytes := []string{}, ""
		for _, message := range step.messages {
			texts = append(texts, message.text)
			bytes += message.bytes
		}
		fmt.Printf("  sent:     %s\n", strings.Join(texts, "\n            "))
		before := packets(conn.Conn)
		if _, err := conn.Conn.Write([]byte(bytes)); err != nil {
			return err
		}

		replies, rows := []string{}, 0
		wait := silence
		if step.wantReplies {
			wait = 60 * time.Second // For the first reply, as the server may have to generate a plan
		}
		for {
			conn.Conn.SetReadDeadline(time.Now().Add(wait))
			reply, err := conn.Frontend.Receive()
			if errors.Is(err, os.ErrDeadlineExceeded) {
				break
			} else if err != nil {
				return err
			}
			wait = silence
			name := strings.TrimPrefix(fmt.Sprintf("%T", reply), "*pgproto3.")
			if name == "NoticeResponse" {
				continue // Rocto sends its log messages as notices, depending on its verbosity
			} else if name == "DataRow" {
				rows++
				if rows > 1 {
					continue
				}
			}
			replies = append(replies, name)
		}
		text := strings.Join(replies, " ")
		if rows > 0 {
			text = strings.Replace(text, "DataRow", fmt.Sprintf("%d*DataRow", rows), 1)
		}
		if text == "" {
			text = "nothing"
		}
		number := packets(conn.Conn) - before
		if rows > 100 {
			// PostgreSQL and rocto do not fill their buffers in exactly the same way
			fmt.Printf("  received: %s\n            in fewer than 20 packets: %t\n", text, number < 20)
		} else {
			fmt.Printf("  received: %s\n            packets: %d\n", text, number)
		}
	}
	return nil
}

func main() {
	conn, err := pgconn.Connect(context.Background(), "host=127.0.0.1 port="+os.Args[1]+" user="+os.Args[2]+
		" password=ydbrocks dbname="+os.Args[3]+" sslmode=disable")
	if err != nil {
		panic(err)
	}
	hijacked, err := conn.Hijack()
	if err == nil {
		err = run(hijacked, cases[os.Args[4]])
	}
	if err != nil {
		fmt.Printf("  ERROR: %v\n", err)
	}
}
