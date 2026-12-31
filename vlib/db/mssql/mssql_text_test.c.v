// vtest build: started_mssql?
module mssql

#include "@VEXEROOT/vlib/db/mssql/testdata/text_driver.h"

fn C.test_cell(value &u8, length i32, width i32, unknown i32)
fn C.test_parameter_type() i32

fn test_unicode_parameter_type() ! {
	mut h := HStmt{}
	h.reserve_param_indicators(2)
	h.bind_parameter(1, '日本', false)!
	assert C.test_parameter_type() == C.SQL_WVARCHAR
	assert h.param_indicators[0] == '日本'.len
	h.bind_parameter(2, '10', true)!
	assert C.test_parameter_type() == C.SQL_BIGINT
}

fn read_test_cell(value string, width int, unknown bool) !Row {
	C.test_cell(value.str, i32(value.len), i32(width), i32(unknown))
	mut h := HStmt{}
	h.prepare_read()!
	rows := h.read_rows()!
	assert rows.len == 1
	return rows[0]
}

fn test_utf8_column_length_is_not_a_byte_limit() ! {
	text := 'éééée'
	assert read_test_cell(text, 5, false)!.val(0) == text
}

fn test_max_columns_return_all_chunks() ! {
	assert read_test_cell('hello', 0, false)!.val(0) == 'hello'
	for text in ['x'.repeat(4096), 'x'.repeat(4097), '日本'.repeat(2000)] {
		for unknown in [false, true] {
			assert read_test_cell(text, 0, unknown)!.val(0) == text
		}
	}
	empty := read_test_cell('', 0, false)!
	assert empty.val(0) == ''
	assert !empty.is_null(0)
}

fn test_embedded_nul_in_truncated_text() ! {
	for text in ['a\x00' + 'b'.repeat(5000), 'a\x00' + '日本'.repeat(2000)] {
		for unknown in [false, true] {
			got := read_test_cell(text, 0, unknown)!.val(0)
			assert got.len == text.len
			assert got == text
		}
	}
}

fn test_get_data_null_does_not_use_buffer_contents() ! {
	// The fixture represents SQL NULL by a null pointer.
	C.test_cell(unsafe { nil }, 0, 0, 0)
	mut h := HStmt{}
	h.prepare_read()!
	rows := h.read_rows()!
	assert rows.len == 1
	assert rows[0].is_null(0)
	assert rows[0].val(0) == ''
}

fn test_no_matching_rows_with_and_without_parameters() ! {
	mut conn := Connection{}
	direct := conn.query('DELETE FROM items WHERE id = 0')!
	assert direct.num_rows_affected == 0
	assert direct.rows.len == 0 && direct.names.len == 0
	bound := conn.exec('UPDATE items SET n = 1 WHERE id = ?', ['0'])!
	assert bound.num_rows_affected == 0
	assert bound.rows.len == 0 && bound.names.len == 0
}
