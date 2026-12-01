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

/* YDBOcto#1174 : A bind parameter whose value is the empty string (JDBC "setString(n, \"\")") is NULL, as the literal '' is.
 * Before YDBOcto#1174, rocto passed it on as an empty string, which is not NULL, so the same query gave a different result
 * for a bound '' than for the literal ''. Each query below prints its rows (a NULL column value prints as NULL).
 */
public class TJC028 {
	static void runQuery(PreparedStatement preparedStatement, String description) {
		System.out.printf("%s%n", description);
		try {
			if (preparedStatement.execute()) {
				ResultSet	  resultSet = preparedStatement.getResultSet();
				ResultSetMetaData metaData = resultSet.getMetaData();
				int		  columnCount = metaData.getColumnCount();
				int		  rowCount = 0;

				while (resultSet.next()) {
					rowCount++;
					StringBuilder row = new StringBuilder();
					for (int i = 1; i <= columnCount; i++) {
						String value = resultSet.getString(i);
						if (1 < i) {
							row.append("|");
						}
						row.append((null == value) ? "NULL" : value);
					}
					System.out.printf("  %s%n", row);
				}
				if (0 == rowCount) {
					System.out.printf("  (0 rows)%n");
				}
			} else {
				System.out.printf("  %d row(s) affected%n", preparedStatement.getUpdateCount());
			}
		} catch (SQLException e) {
			System.out.printf("  SQL State: %s : %s%n", e.getSQLState(), e.getMessage());
		}
	}

	public static void main(String args[]) {
		Properties props = new Properties();
		props.setProperty("user", System.getProperty("user.name"));
		props.setProperty("password", "ydbrocks");
		props.setProperty("ssl", "false");
		props.setProperty("sslmode", "disable");
		props.setProperty("preferQueryMode", "extended");

		String connectionString = "jdbc:postgresql://localhost:" + args[0] + "/";
		int    exitStatus = 0;
		try (Connection conn = DriverManager.getConnection(connectionString, props)) {
			PreparedStatement ps;

			System.out.printf("# The literal '' is NULL. Each statement below binds '' and must give the same result.%n");
			ps = conn.prepareStatement("SELECT '' IS NULL");
			runQuery(ps, "SELECT '' IS NULL (literal)");
			ps = conn.prepareStatement("SELECT ? IS NULL");
			ps.setString(1, "");
			runQuery(ps, "SELECT setString('') IS NULL (before YDBOcto#1174: f)");
			ps = conn.prepareStatement("SELECT COALESCE(?, 'was NULL')");
			ps.setString(1, "");
			runQuery(ps, "SELECT COALESCE(setString(''), 'was NULL') (before YDBOcto#1174: an empty string)");
			ps = conn.prepareStatement("SELECT '[' || ? || ']'");
			ps.setString(1, "");
			runQuery(ps, "SELECT '[' || setString('') || ']'");
			ps = conn.prepareStatement("SELECT id FROM names WHERE lastname = ? ORDER BY id");
			ps.setString(1, "");
			runQuery(ps, "SELECT id FROM names WHERE lastname = setString('') ORDER BY id (= NULL is never true)");
			ps = conn.prepareStatement("SELECT id FROM names WHERE lastname LIKE ? ORDER BY id");
			ps.setString(1, "");
			runQuery(ps, "SELECT id FROM names WHERE lastname LIKE setString('') ORDER BY id (LIKE NULL is never true)");

			System.out.printf("# A value that is not empty is not NULL: a space, and the same prepared statement bound again to 'x'.%n");
			ps = conn.prepareStatement("SELECT ? IS NULL");
			ps.setString(1, " ");
			runQuery(ps, "SELECT setString(' ') IS NULL");
			ps.setString(1, "x");
			runQuery(ps, "SELECT setString('x') IS NULL");
		} catch (SQLException e) {
			System.err.format("SQL State: %s\n%s\n", e.getSQLState(), e.getMessage());
			exitStatus = 1;
		} catch (Exception e) {
			e.printStackTrace();
			exitStatus = 1;
		}
		System.exit(exitStatus);
	}
}
