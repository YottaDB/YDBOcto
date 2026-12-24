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

/* YDBOcto#1236 : Run a prepared statement several times, to test that rocto does not update the database to get a cursor id.
 * With a prepare threshold of 1, the driver sends one Parse message, and reuses the prepared statement for each run.
 * With a prepare threshold of 0, it sends a Parse message for each run.
 */
public class TJC030 {
	static void runQueries(String connectionString, Properties props, String prepareThreshold) throws SQLException {
		String query = "SELECT firstname FROM names WHERE id = ?";

		System.out.printf("%s (prepareThreshold = %s)%n", query, prepareThreshold);
		props.setProperty("prepareThreshold", prepareThreshold);
		try (Connection	       conn = DriverManager.getConnection(connectionString, props);
		     PreparedStatement preparedStatement = conn.prepareStatement(query)) {
			for (int id = 1; id <= 5; id++) {
				preparedStatement.setInt(1, id);
				try (ResultSet resultSet = preparedStatement.executeQuery()) {
					while (resultSet.next()) {
						System.out.printf("  id = %d: %s%n", id, resultSet.getString(1));
					}
				}
			}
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
		try {
			runQueries(connectionString, props, "1");
			runQueries(connectionString, props, "0");
		} catch (SQLException e) {
			System.err.format("SQL State: %s\n%s\n", e.getSQLState(), e.getMessage());
			exitStatus = 1;
		}
		System.exit(exitStatus);
	}
}
