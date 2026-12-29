/****************************************************************
 *								*
 * Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/


import java.sql.*;
import java.util.Properties;

/* YDBOcto#1226 : Read the results of queries in batches, with "setFetchSize()", and with "setMaxRows()"
 *
 * The fetch size only sets how many rows the driver gets from the server at a time. The program must get all rows of the
 * query with any fetch size. The maximum number of rows limits how many the program gets in total.
 *
 * With auto-commit off, the driver sends an Execute message with the fetch size as its row limit, and a Sync message, for
 * each batch. It must get the same rows in the same order as with no fetch size. This prints how many rows each run
 * got, and the first and last value. After the first run of a query, it also prints how many rows that first run got, and
 * whether the rows are the same.
 */
public class TJC031 {
	static final int STOP = 5000; // More rows than any query here returns, so that a result without an end is noticed

	static String read(ResultSet resultSet) throws SQLException {
		StringBuilder rows = new StringBuilder();
		for (int count = 0; resultSet.next(); count++) {
			if (count == STOP)
				return rows + "(stopped)";
			rows.append(resultSet.getString(1)).append(' ');
		}
		return rows.toString();
	}

	static int count(String rows) {
		return rows.isEmpty() ? 0 : rows.trim().split(" ").length;
	}

	static void run(Connection conn, String query, int maxRows, int[] fetchSizes) throws SQLException {
		String all = null;

		System.out.println(query + (0 < maxRows ? "  -- setMaxRows(" + maxRows + ")" : ""));
		for (int fetchSize : fetchSizes) {
			String rows;
			try (Statement statement = conn.createStatement()) {
				statement.setMaxRows(maxRows);
				statement.setFetchSize(fetchSize);
				rows = read(statement.executeQuery(query));
				conn.commit();
			} catch (SQLException e) {
				rows = "ERROR: " + e.getMessage();
				conn.rollback();
			}
			String of = (all == null) ? "" : " of " + count(all);
			if (all == null)
				all = rows;
			String[] values = rows.trim().split(" ");
			System.out.printf("  fetch size %3d: got %4d%s rows, %s to %s%s%n", fetchSize, count(rows), of, values[0],
					  values[values.length - 1], rows.equals(all) ? "" : "  <-- WRONG");
		}
	}

	/* Run a prepared statement in several transactions
	 *
	 * After a few runs, the driver also prepares the BEGIN and COMMIT, and from then on only executes them.
	 */
	static void runPrepared(Connection conn, String query, int fetchSize) throws SQLException {
		System.out.println(query + "  -- prepared, with fetch size " + fetchSize);
		try (PreparedStatement statement = conn.prepareStatement(query)) {
			statement.setFetchSize(fetchSize);
			for (int transaction = 1; transaction <= 8; transaction++) {
				String result;
				try {
					result = "got " + count(read(statement.executeQuery())) + " rows";
					conn.commit();
				} catch (SQLException e) {
					result = "ERROR: " + e.getMessage();
					conn.rollback();
				}
				System.out.println("  transaction " + transaction + ": " + result);
			}
		}
	}

	public static void main(String args[]) throws SQLException {
		Properties props = new Properties();
		props.setProperty("user", System.getProperty("user.name"));
		props.setProperty("password", "ydbrocks");
		props.setProperty("sslmode", "disable");
		props.setProperty("socketTimeout", "60");

		try (Connection conn = DriverManager.getConnection("jdbc:postgresql://localhost:" + args[0] + "/", props)) {
			conn.setAutoCommit(false); // The driver ignores the fetch size otherwise
			if (args[2].equals("count")) {
				// The function increments ^count, so the caller sees how many rows rocto computed
				run(conn, "SELECT tjccount(id) FROM tjc031", Integer.parseInt(args[3]),
				    new int[] {Integer.parseInt(args[4])});
				return;
			}
			int[] fetchSizes = {0, 250, 200, 600, 601};
			run(conn, "SELECT id FROM tjc031", 0, fetchSizes);
			run(conn, "SELECT id FROM tjc031 ORDER BY id DESC", 0, fetchSizes);
			run(conn, "SELECT id FROM tjc031 LIMIT 300", 0, fetchSizes);
			run(conn, "SELECT id FROM tjc031", 300, fetchSizes);
			run(conn, "SELECT id FROM tjc031 UNION SELECT id FROM tjc031", 0, fetchSizes);
			run(conn, "SELECT id FROM tjc031 WHERE id > 700 UNION SELECT id FROM tjc031 WHERE id > 598", 3, new int[] {0});
			runPrepared(conn, "SELECT id FROM tjc031", 250);
		}
	}
}
