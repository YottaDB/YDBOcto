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

#include <assert.h>

#include "octo.h"
#include "octo_types.h"
#include "logical_plan.h"

char *lp_get_aggregate_plan_helper_func_name(LPActionType type) {
	char *m_func;

	/* COUNT(*), COUNT(column) and COUNT(TABLE.*) have no helper: the plan increments the count in line
	 * (see "src/m_templates/tmpl_tablejoin_body_group_by.ctemplate"), so they reach the "default:" case.
	 */
	switch (type) {
	case LP_AGGREGATE_FUNCTION_AVG:
		m_func = "Avg";
		break;
	case LP_AGGREGATE_FUNCTION_MIN:
		m_func = "Min";
		break;
	case LP_AGGREGATE_FUNCTION_MAX:
		m_func = "Max";
		break;
	case LP_AGGREGATE_FUNCTION_SUM:
		m_func = "Sum";
		break;
	case LP_AGGREGATE_FUNCTION_COUNT_DISTINCT:
	case LP_AGGREGATE_FUNCTION_COUNT_DISTINCT_TABLE_ASTERISK:
		m_func = "CountDistinct";
		break;
	case LP_AGGREGATE_FUNCTION_AVG_DISTINCT:
		m_func = "AvgDistinct";
		break;
	case LP_AGGREGATE_FUNCTION_SUM_DISTINCT:
		m_func = "SumDistinct";
		break;
	default:
		assert(FALSE);
		m_func = NULL;
		break;
	}
	return m_func;
}
