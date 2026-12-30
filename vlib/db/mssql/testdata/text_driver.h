#ifdef _WIN32
#include <mssql.h>
#else
#include <sql.h>
#include <sqlext.h>
#endif
#include <string.h>

// Simulate one result cell, with no external driver or database.
static const unsigned char *test_value;
static SQLLEN test_remaining;
static int test_fetched, test_unknown, test_type;
static SQLLEN test_width, test_bound_len;
static void *test_bound;
static SQLLEN *test_indicator;

static void test_cell(const unsigned char *value, int length, int width, int unknown) {
    test_value = value;
    test_remaining = value ? (SQLLEN)length : SQL_NULL_DATA;
    test_fetched = 0;
    test_unknown = unknown;
    test_width = width;
    test_bound = NULL;
}

static SQLRETURN test_read(void *out, SQLLEN capacity, SQLLEN *indicator) {
    *indicator = test_remaining;
    if (test_remaining == SQL_NULL_DATA) return SQL_SUCCESS;
    SQLLEN n = test_remaining < capacity ? test_remaining : capacity - 1;
    // Some drivers leave space unused to avoid splitting a UTF-8 character.
    if (test_unknown && n < test_remaining) {
        while (n > 0 && (test_value[n] & 0xc0) == 0x80) --n;
    }
    memcpy(out, test_value, n);
    ((char *)out)[n] = 0;
    test_value += n;
    test_remaining -= n;
    if (!test_remaining) return SQL_SUCCESS;
    if (test_unknown) *indicator = SQL_NO_TOTAL;
    return SQL_SUCCESS_WITH_INFO;
}

static SQLRETURN test_fetch(void) {
    if (test_fetched++) return SQL_NO_DATA;
    if (test_bound) return test_read(test_bound, test_bound_len, test_indicator);
    return SQL_SUCCESS;
}

static int test_parameter_type(void) { return test_type; }

#define SQLBindParameter(h,i,io,c,t,s,d,p,b,n) (test_type = (t), SQL_SUCCESS)
#define SQLNumResultCols(h,n) (*(n) = 1, SQL_SUCCESS)
#undef SQLColAttribute
#define SQLColAttribute(h,i,f,p,b,s,n) (*(SQLLEN *)(n) = test_width, SQL_SUCCESS)
#define SQLBindCol(h,i,t,p,b,n) (test_bound = (p), test_bound_len = (b), test_indicator = (n), SQL_SUCCESS)
#define SQLFetch(h) test_fetch()
#define SQLGetData(h,i,t,p,b,n) test_read((p),(b),(n))

// Simulate a searched update or delete with no matching rows.
#define SQLAllocHandle(t,h,p) SQL_SUCCESS
#undef SQLExecDirect
#define SQLExecDirect(h,s,n) SQL_NO_DATA
#undef SQLPrepare
#define SQLPrepare(h,s,n) SQL_SUCCESS
#define SQLExecute(h) SQL_NO_DATA
