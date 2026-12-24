#################################################################
#								#
# Copyright (c) 2026 YottaDB LLC and/or its subsidiaries.	#
# All rights reserved.						#
#								#
#	This source code contains the intellectual property	#
#	of its copyright holder(s), and is made available	#
#	under a license.  If you do not know the terms of	#
#	the license, please stop and do not read further.	#
#								#
#################################################################

-- TIJ08 : OCTO317 : The tables of a query with an INNER JOIN are read in another order than the one written

-- The constant condition is on the last table, a chain of 2, 3, 4 and 5 tables
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.ShipperID = 1 ORDER BY o.OrderID;
SELECT c.CustomerName, o.OrderID, d.Quantity FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN OrderDetails d ON d.OrderID = o.OrderID WHERE d.ProductID = 11 ORDER BY d.OrderDetailID;
SELECT c.CustomerName, d.Quantity, p.ProductName FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN OrderDetails d ON d.OrderID = o.OrderID INNER JOIN Products p ON p.ProductID = d.ProductID WHERE p.ProductName = 'Tofu' ORDER BY d.OrderDetailID;
SELECT c.CustomerName, d.Quantity, s.SupplierName FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN OrderDetails d ON d.OrderID = o.OrderID INNER JOIN Products p ON p.ProductID = d.ProductID INNER JOIN Suppliers s ON s.SupplierID = p.SupplierID WHERE s.Country = 'Japan' ORDER BY d.OrderDetailID;

-- The constant condition is on a table in the middle, or in an ON condition, or is an IN, on a key column, or on two tables
SELECT c.CustomerName, d.Quantity FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN OrderDetails d ON d.OrderID = o.OrderID WHERE o.EmployeeID = 5 ORDER BY d.OrderDetailID;
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID AND o.ShipperID = 2 ORDER BY o.OrderID;
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.EmployeeID IN (3, 7) ORDER BY o.OrderID;
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.OrderID = 10250;
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN Shippers s ON s.ShipperID = o.ShipperID WHERE o.EmployeeID = 4 AND s.ShipperName = 'Speedy Express' ORDER BY o.OrderID;

-- A star: three tables around nwOrders, with the conditions of each kind that moves with its tables
SELECT c.CustomerName, e.LastName, s.ShipperName FROM nwCustomers c INNER JOIN Shippers s ON s.ShipperID < 3 INNER JOIN nwOrders o ON o.CustomerID = c.CustomerID AND o.ShipperID = s.ShipperID INNER JOIN Employees e ON e.EmployeeID = o.EmployeeID WHERE o.EmployeeID = 1 ORDER BY o.OrderID;
SELECT c.CustomerName, o.OrderID, d.Quantity FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN OrderDetails d ON d.OrderID = o.OrderID AND (d.Quantity > c.CustomerID OR d.Quantity < 10) WHERE d.ProductID = 11 AND c.CustomerID + o.ShipperID > 20 ORDER BY d.OrderDetailID;
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID AND 1 = 1 WHERE o.ShipperID = 1 AND upper(c.Country) = 'GERMANY' AND CASE WHEN c.CustomerID > 10 THEN o.EmployeeID ELSE 1 END < 5 ORDER BY o.OrderID;

-- INNER JOIN with CROSS JOIN and NATURAL JOIN
SELECT count(*) FROM Shippers s CROSS JOIN nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.EmployeeID = 5;
SELECT count(*) FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID CROSS JOIN Categories g WHERE o.EmployeeID = 5 AND g.CategoryID = 2;
SELECT o.OrderID, d.Quantity FROM nwOrders o NATURAL JOIN OrderDetails d INNER JOIN Products p ON p.ProductID = d.ProductID WHERE p.ProductName = 'Tofu' ORDER BY d.OrderDetailID;

-- A table joined to itself, a derived table, a VALUES clause, a sub-query in a condition, and a correlated sub-query
SELECT a.OrderID, b.OrderID FROM nwOrders a INNER JOIN nwOrders b ON a.CustomerID = b.CustomerID WHERE b.EmployeeID = 5 ORDER BY b.OrderID, a.OrderID;
SELECT c.CustomerName, x.OrderID FROM nwCustomers c INNER JOIN (SELECT OrderID, CustomerID FROM nwOrders WHERE ShipperID = 3) x ON x.CustomerID = c.CustomerID INNER JOIN OrderDetails d ON d.OrderID = x.OrderID WHERE d.ProductID = 11 ORDER BY x.OrderID;
SELECT c.CustomerName, v.column1 FROM nwCustomers c INNER JOIN (VALUES (1), (2), (3)) v ON v.column1 < c.CustomerID INNER JOIN nwOrders o ON o.CustomerID = c.CustomerID WHERE o.OrderID = 10250 ORDER BY v.column1;
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID AND o.OrderID IN (SELECT d.OrderID FROM OrderDetails d WHERE d.Quantity > 50) WHERE o.ShipperID = 2 ORDER BY o.OrderID;
SELECT s.ShipperName, (SELECT count(*) FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.ShipperID = s.ShipperID) FROM Shippers s ORDER BY s.ShipperID;

-- OR in the WHERE clause: each side has its own order of the tables, and a row that matches both is returned once
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.ShipperID = 1 OR c.Country = 'Germany' ORDER BY o.OrderID;
SELECT count(*) FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID INNER JOIN OrderDetails d ON d.OrderID = o.OrderID WHERE o.ShipperID = 1 OR d.ProductID = 11 OR c.CustomerID = 20;

-- GROUP BY, DISTINCT, LIMIT, and OUTER JOINs, with which the order does not change
SELECT c.Country, count(*) FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.ShipperID = 1 GROUP BY c.Country ORDER BY c.Country;
SELECT DISTINCT c.Country FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.EmployeeID = 5 ORDER BY c.Country;
SELECT c.CustomerID, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.ShipperID = 1 ORDER BY c.CustomerID, o.OrderID LIMIT 5;
SELECT c.CustomerName, o.OrderID, d.Quantity FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID LEFT JOIN OrderDetails d ON d.OrderID = o.OrderID AND d.Quantity > 40 WHERE o.ShipperID = 1 ORDER BY o.OrderID, d.OrderDetailID;

-- A NATURAL JOIN, then a CROSS JOIN, then an INNER JOIN whose table comes first
SELECT o.OrderID, d.OrderDetailID, s.ShipperName, p.ProductName FROM nwOrders o NATURAL JOIN OrderDetails d CROSS JOIN Shippers s INNER JOIN Products p ON p.ProductID = d.ProductID WHERE p.ProductName = 'Tofu' AND s.ShipperID = o.ShipperID;

-- A range on a table that is also looked up from another table
SELECT c.CustomerName, o.OrderID FROM nwOrders o INNER JOIN nwCustomers c ON c.CustomerID = o.CustomerID WHERE o.EmployeeID > 2 AND c.Country = 'Germany';
SELECT c.CustomerName, o.OrderID, d.Quantity FROM nwCustomers c INNER JOIN nwOrders o ON o.CustomerID = c.CustomerID AND o.EmployeeID > 5 INNER JOIN OrderDetails d ON d.OrderID = o.OrderID WHERE d.ProductID = 11;
-- The constant has a cast
SELECT c.CustomerName, o.OrderID FROM nwCustomers c INNER JOIN nwOrders o ON c.CustomerID = o.CustomerID WHERE o.ShipperID = '1'::integer;
