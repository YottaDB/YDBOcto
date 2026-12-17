/****************************************************************
 *								*
 * Copyright (c) 2019-2026 YottaDB LLC and/or its subsidiaries.	*
 * All rights reserved.						*
 *								*
 *	This source code contains the intellectual property	*
 *	of its copyright holder(s), and is made available	*
 *	under a license.  If you do not know the terms of	*
 *	the license, please stop and do not read further.	*
 *								*
 ****************************************************************/

drop_table_statement
  : DROP TABLE qualified_identifier drop_behavior drop_data_retention {
      INVOKE_DROP_TABLE_STATEMENT($$, $qualified_identifier, $drop_behavior, $drop_data_retention, FALSE);
    }
  | DROP TABLE IF EXISTS qualified_identifier drop_behavior drop_data_retention {
      INVOKE_DROP_TABLE_STATEMENT($$, $qualified_identifier, $drop_behavior, $drop_data_retention, TRUE);
    }
  | DROP TABLE sql_identifier drop_behavior drop_data_retention {
      $sql_identifier->v.value->type = COLUMN_REFERENCE;
      INVOKE_DROP_TABLE_STATEMENT($$, $sql_identifier, $drop_behavior, $drop_data_retention, FALSE);
    }
  | DROP TABLE IF EXISTS sql_identifier drop_behavior drop_data_retention {
      $sql_identifier->v.value->type = COLUMN_REFERENCE;
      INVOKE_DROP_TABLE_STATEMENT($$, $sql_identifier, $drop_behavior, $drop_data_retention, TRUE);
    }
  ;

drop_view_statement
  : DROP VIEW drop_view_or_index_name {
      INVOKE_DROP_VIEW_STATEMENT($$, $drop_view_or_index_name, FALSE);
    }
  | DROP VIEW IF EXISTS drop_view_or_index_name {
      INVOKE_DROP_VIEW_STATEMENT($$, $drop_view_or_index_name, TRUE);
    }
  ;

drop_index_statement
  : DROP INDEX drop_view_or_index_name {
      INVOKE_DROP_INDEX_STATEMENT($$, $drop_view_or_index_name, FALSE);
    }
  | DROP INDEX IF EXISTS drop_view_or_index_name {
      INVOKE_DROP_INDEX_STATEMENT($$, $drop_view_or_index_name, TRUE);
    }
  ;

/* The name in DROP VIEW and DROP INDEX
 *
 * "IF EXISTS" stays in each statement's rules, not in an optional rule of its own. "IF" is also a "sql_identifier",
 * so an optional rule would give a shift/reduce conflict on "IF".
 */
drop_view_or_index_name
  : column_name { $$ = $column_name; }
  | sql_identifier {
      $sql_identifier->v.value->type = COLUMN_REFERENCE;
      $$ = $sql_identifier;
    }
  ;

drop_function_statement
  : DROP FUNCTION function_name optional_function_parameter_type_list {
	INVOKE_DROP_FUNCTION($$, $function_name, $optional_function_parameter_type_list, FALSE);
    }
  | DROP FUNCTION IF EXISTS function_name optional_function_parameter_type_list {
	INVOKE_DROP_FUNCTION($$, $function_name, $optional_function_parameter_type_list, TRUE);
    }
  | DROP FUNCTION PARENLESS_FUNCTION optional_function_parameter_type_list {
	INVOKE_DROP_FUNCTION($$, $PARENLESS_FUNCTION, $optional_function_parameter_type_list, FALSE);
    }
  | DROP FUNCTION IF EXISTS PARENLESS_FUNCTION optional_function_parameter_type_list {
	INVOKE_DROP_FUNCTION($$, $PARENLESS_FUNCTION, $optional_function_parameter_type_list, TRUE);
    }
  ;

optional_function_parameter_type_list
  : /* Empty */ { $$ = NULL; }
  | LEFT_PAREN function_parameter_type_list RIGHT_PAREN {
      $$ = $function_parameter_type_list;
    }
  ;

drop_behavior
  : /* Empty */ { $$ = NULL; }
  | CASCADE {
      INVOKE_DROP_BEHAVIOR($$, OPTIONAL_CASCADE);
    }
  | RESTRICT {
      INVOKE_DROP_BEHAVIOR($$, OPTIONAL_RESTRICT);
    }
  ;

/* Note: C code using this element should cast it back to type `enum OptionalKeyword` */
drop_data_retention
  : /* Empty */ {
      $$ = (SqlStatement *)NO_KEYWORD;
  }
  | KEEPDATA {
      $$ = (SqlStatement *)OPTIONAL_KEEPDATA;
    }
  ;
