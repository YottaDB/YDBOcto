.. #################################################################
.. #								   #
.. # Copyright (c) 2020-2026 YottaDB LLC and/or its subsidiaries.  #
.. # All rights reserved.					   #
.. #								   #
.. #	This source code contains the intellectual property	   #
.. #	of its copyright holder(s), and is made available	   #
.. #	under a license.  If you do not know the terms of	   #
.. #	the license, please stop and do not read further.	   #
.. #								   #
.. #################################################################

==========
Pitfalls
==========

.. contents::
   :depth: 2

--------------------------------------
The first query on a column is slow
--------------------------------------

  The first query that searches, sorts or aggregates on a column builds an index of that column, and so reads the whole table. On a large table this can take a while. Later queries use the index, and run fast.

  To build the index ahead of time, for example before users run queries, use :code:`CREATE INDEX`:

  .. code-block:: SQL

     CREATE INDEX names_lastname ON names (lastName);

  To stop queries from building indexes, set :code:`autoindex = false` in :code:`octo.conf` (see :ref:`config-autoindex`). Queries then use only the indexes that exist.

-------------------------------------
An index is out of sync with its data
-------------------------------------

  Octo keeps each index up to date as the data changes. If an index and its data get out of sync, you can rebuild the index.

  For one index, drop it and create it again. ``\d table_name`` lists the indexes of a table:

  .. code-block:: SQL

     DROP INDEX names_lastname;
     CREATE INDEX names_lastname ON names (lastName);

  An automatic index has a name that ends in :code:`_autoindex`, maybe followed by a number. Drop it, and the next query that needs it builds it again:

  .. code-block:: SQL

     DROP INDEX names_firstname_autoindex;

  To drop every index of a table, or of every table, use :code:`DISCARD XREFS`:

  .. code-block:: SQL

     DISCARD XREFS names;
     DISCARD XREFS;

  :code:`DISCARD XREFS` drops the indexes made by :code:`CREATE INDEX` too. Note them with ``\d`` first, and run their :code:`CREATE INDEX` statements again afterwards.

----------------------------------
Indexes take space in the database
----------------------------------

  To shrink a database, e.g. before you copy or archive it, drop its indexes with :code:`DISCARD XREFS` (see above). Octo builds the automatic indexes again as queries need them.

-------------------------------------------------
An index on a function does not see its new code
-------------------------------------------------

  An index on an expression that calls a function made with :code:`CREATE FUNCTION` keeps the values that the old M code computed. After a change to that M code, drop the index and create it again:

  .. code-block:: SQL

     DROP INDEX names_initials;
     CREATE INDEX names_initials ON names (initials(firstName));

-------------------------------------------------
Queries return wrong rows with ydb_link=RECURSIVE
-------------------------------------------------

  Do not set :code:`ydb_link=RECURSIVE` for :code:`octo` or :code:`rocto`. See :ref:`ydb_link in ROcto <rocto-ydb-link>`.
