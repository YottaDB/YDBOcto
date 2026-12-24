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
import java.time.*;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;

/* YDBOcto#1237, YDBOcto#1228 : Result columns in binary format: date/time types, NULL values and integers that do not fit in
 * an int4.
 *
 * The PostgreSQL JDBC driver asks for a result column in binary format from the 2nd run of a server-side prepared statement
 * on, if it knows the binary format of its type. "prepareThreshold=1" makes every prepared statement a server-side one, and
 * "binaryTransfer=false" turns the binary format off.
 */
public class TJC029 {
	static final String[] COLUMNS = {"d", "t", "ttz", "ts", "tstz", "i"};

	static Connection connect(String port, String binaryTransfer) throws SQLException {
		Properties props = new Properties();
		props.setProperty("user", System.getProperty("user.name"));
		props.setProperty("password", "ydbrocks");
		props.setProperty("ssl", "false");
		props.setProperty("sslmode", "disable");
		props.setProperty("preferQueryMode", "extended");
		props.setProperty("prepareThreshold", "1");
		props.setProperty("binaryTransfer", binaryTransfer);
		props.setProperty("socketTimeout", "60"); // In seconds. Without it, a DataRow of the wrong length can hang this test.
		return DriverManager.getConnection("jdbc:postgresql://localhost:" + port + "/", props);
	}

	/* Return the value of a column as text that does not depend on the time zone of the test: a value with a time zone is
	 * shown in UTC.
	 */
	static String getValue(ResultSet resultSet, String column) throws SQLException {
		Object value;

		switch (column) {
		case "d":
			value = resultSet.getObject(column, LocalDate.class);
			break;
		case "t":
			value = resultSet.getObject(column, LocalTime.class);
			break;
		case "ttz":
			OffsetTime offsetTime = resultSet.getObject(column, OffsetTime.class);
			value = (null == offsetTime) ? null : offsetTime.withOffsetSameInstant(ZoneOffset.UTC);
			break;
		case "ts":
			value = resultSet.getObject(column, LocalDateTime.class);
			break;
		case "tstz":
			OffsetDateTime offsetDateTime = resultSet.getObject(column, OffsetDateTime.class);
			value = (null == offsetDateTime) ? null : offsetDateTime.withOffsetSameInstant(ZoneOffset.UTC);
			break;
		default:
			// Not getObject(): for an int4 column, that fails in the driver if the value does not fit in one
			value = resultSet.getString(column);
			break;
		}
		return (null == value) ? "NULL" : value.toString();
	}

	/* Test if the server sent a column in binary format
	 *
	 * This calls "org.postgresql.PGResultSetMetaData.getFormat()" by its name, as the driver is not there when this is compiled.
	 */
	static boolean isBinary(ResultSet resultSet, String column) throws SQLException {
		ResultSetMetaData metaData = resultSet.getMetaData();

		try {
			Object format = metaData.getClass().getMethod("getFormat", int.class).invoke(metaData, resultSet.findColumn(column));
			return format.equals(1);
		} catch (ReflectiveOperationException e) {
			throw new SQLException(e);
		}
	}

	/* Run a prepared statement, print the format of each of its columns, and return its rows
	 *
	 * An error is returned as a row too, after the rows that came before it.
	 */
	static List<String> runQuery(PreparedStatement preparedStatement, String[] columns) {
		List<String> rows = new ArrayList<>();

		try (ResultSet resultSet = preparedStatement.executeQuery()) {
			StringBuilder header = new StringBuilder("  ");

			for (String column : columns) {
				header.append(column).append(isBinary(resultSet, column) ? " (binary) | " : " (text) | ");
			}
			System.out.println(header.substring(0, header.length() - 3));
			while (resultSet.next()) {
				StringBuilder row = new StringBuilder();

				for (String column : columns) {
					row.append(getValue(resultSet, column)).append(" | ");
				}
				rows.add(row.substring(0, row.length() - 3));
			}
		} catch (SQLException e) {
			rows.add(String.format("SQL State: %s : %s", e.getSQLState(), e.getMessage()));
		}
		return rows;
	}

	static void printRows(List<String> rows) {
		for (String row : rows) {
			System.out.printf("  %s%n", row);
		}
	}

	/* Compare the rows of a run with the expected ones, and print the rows that differ. Return whether all are the same. */
	static boolean compareRows(List<String> expectedRows, List<String> rows) {
		if (expectedRows.equals(rows)) {
			System.out.printf("  Same %d rows as run 1 in text format%n", rows.size());
			return true;
		}
		for (int i = 0; i < Math.max(expectedRows.size(), rows.size()); i++) {
			String expected = (i < expectedRows.size()) ? expectedRows.get(i) : "(no row)";
			String actual = (i < rows.size()) ? rows.get(i) : "(no row)";

			if (!expected.equals(actual)) {
				System.out.printf("  DIFFERENT row %d%n    Expected: %s%n    Actual:   %s%n", i + 1, expected, actual);
			}
		}
		return false;
	}

	public static void main(String args[]) {
		int	     exitStatus = 0;
		List<String> expectedRows = null;

		for (String binaryTransfer : new String[] {"false", "true"}) {
			System.out.printf("# Read all date/time types and an INTEGER 3 times, with binaryTransfer=%s%n", binaryTransfer);
			try (Connection conn = connect(args[0], binaryTransfer);
			     PreparedStatement ps = conn.prepareStatement("SELECT * FROM TJC029 ORDER BY id")) {
				for (int run = 1; run <= 3; run++) {
					System.out.printf("Run %d%n", run);
					List<String> rows = runQuery(ps, COLUMNS);
					if (null == expectedRows) {
						expectedRows = rows;
						printRows(rows);
					} else if (!compareRows(expectedRows, rows)) {
						exitStatus = 1;
					}
				}
			} catch (SQLException e) {
				System.out.printf("SQL State: %s : %s%n", e.getSQLState(), e.getMessage());
				exitStatus = 1;
			}
		}

		String[] integerColumn = {"i"};

		System.out.printf("# Read an integer that does not fit in an int4 3 times. Expect its value in text format, and then an%n");
		System.out.printf("# error each time, as the driver asks for binary format from the 2nd run on.%n");
		try (Connection conn = connect(args[0], "true");
		     PreparedStatement ps = conn.prepareStatement("SELECT i FROM TJC029B WHERE id = 4")) {
			for (int run = 1; run <= 3; run++) {
				System.out.printf("Run %d%n", run);
				printRows(runQuery(ps, integerColumn));
			}
		} catch (SQLException e) {
			System.out.printf("SQL State: %s : %s%n", e.getSQLState(), e.getMessage());
			exitStatus = 1;
		}

		System.out.printf("# Read integers that do not fit in an int4 in binary format. Expect an error for each. After each%n");
		System.out.printf("# error, read an integer that does fit, to check that the connection still works.%n");
		try (Connection conn = connect(args[0], "true");
		     PreparedStatement ps = conn.prepareStatement("SELECT i FROM TJC029B WHERE id = ?");
		     PreparedStatement psValid = conn.prepareStatement("SELECT i FROM TJC029 WHERE id = 1")) {
			// Two runs of each statement, so that the runs below get their result in binary format
			for (int run = 1; run <= 2; run++) {
				ps.setInt(1, 0); // No such row
				ps.executeQuery().close();
				psValid.executeQuery().close();
			}
			String[] largeIntegers = {"2147483648", "12345678901", "123456789012", "123456789012345678"}; // Rows 1-4 of TJC029B

			for (int id = 1; id <= largeIntegers.length; id++) {
				System.out.printf("Read %s (does not fit)%n", largeIntegers[id - 1]);
				ps.setInt(1, id);
				printRows(runQuery(ps, integerColumn));
				System.out.printf("Read 2147483647 (the largest int4) on the same connection%n");
				printRows(runQuery(psValid, integerColumn));
			}
		} catch (SQLException e) {
			System.out.printf("SQL State: %s : %s%n", e.getSQLState(), e.getMessage());
			exitStatus = 1;
		}

		System.out.printf("# Read an array of dates 3 times. Its type is reported as DATE, but it is not one. Expect its%n");
		System.out.printf("# value in text format, and then an error each time.%n");
		try (Connection conn = connect(args[0], "true");
		     PreparedStatement ps = conn.prepareStatement("SELECT ARRAY(SELECT d FROM TJC029 WHERE id = 1) AS s")) {
			for (int run = 1; run <= 3; run++) {
				System.out.printf("Run %d%n", run);
				printRows(runQuery(ps, new String[] {"s"}));
			}
		} catch (SQLException e) {
			System.out.printf("SQL State: %s : %s%n", e.getSQLState(), e.getMessage());
			exitStatus = 1;
		}
		System.exit(exitStatus);
	}
}
