import os

fn test_mssql_sqllen_out_parameters_preserve_native_storage() ! {
	root := os.join_path(os.vtmp_dir(), 'mssql_sqllen_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	main_v := os.join_path(root, 'main.v')
	out_c := os.join_path(root, 'out.c')
	os.write_file(main_v, 'import db.mssql\n\nfn main() {\n\t_ = mssql.Connection{}\n}\n')!
	generated := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-no-skip-unused', '-o',
		out_c, main_v])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(out_c)!
	mut row_call := ''
	mut attribute_call := ''
	for line in c_source.split_into_lines() {
		if line.contains('SQLRowCount(') && line.contains('hstmt') {
			assert row_call == '', line
			row_call = line.trim_space()
		}
		if line.contains('SQLColAttribute(') && line.contains('hstmt') {
			assert attribute_call == '', line
			attribute_call = line.trim_space()
		}
	}
	assert row_call != '', 'SQLRowCount call was not generated'
	assert attribute_call != '', 'SQLColAttribute call was not generated'

	// Run the actual generated call statements against a native pointer-sized
	// writer. This needs neither ODBC headers/libraries nor a database server.
	// The high bits detect a 32-bit temporary on 64-bit targets; the surrounding
	// canaries also check that the native writes stay inside their output slots.
	row_probe := row_call.replace('h.hstmt', '(SQLHSTMT)0').replace('i16 retcode',
		'SQLRETURN retcode')
	attribute_probe := attribute_call.replace('h->hstmt', '(SQLHSTMT)0')
	header := '#include <stdint.h>
#include <stddef.h>
typedef intptr_t SQLLEN;
typedef void *SQLHSTMT;
typedef void *SQLPOINTER;
typedef int16_t SQLRETURN;
typedef int16_t SQLSMALLINT;
typedef uint16_t SQLUSMALLINT;
#define SQL_DESC_LENGTH 1003

static SQLLEN sqllen_probe_value(void) {
    return (SQLLEN)UINT64_C(0x1122334455667788);
}
static SQLRETURN SQLRowCount(SQLHSTMT statement, SQLLEN *value) {
    *value = sqllen_probe_value();
    return 0;
}
static SQLRETURN SQLColAttribute(SQLHSTMT statement, SQLUSMALLINT column,
    SQLUSMALLINT field, SQLPOINTER text, SQLSMALLINT text_size,
    SQLSMALLINT *text_length, SQLLEN *value) {
    *value = sqllen_probe_value();
    return 0;
}
static int mssql_sqllen_probe(void) {
    struct slot { uintptr_t before; SQLLEN value; uintptr_t after; };
    struct slot rows = { 0x13572468, 0, 0x24681357 };
    struct slot length = { 0x13572468, 0, 0x24681357 };
    SQLUSMALLINT i_col = 1;
    #define count_ret rows.value
    #define size_ret length.value
    ${row_probe}
    if (retcode != 0 || rows.value != sqllen_probe_value()
        || rows.before != 0x13572468 || rows.after != 0x24681357) return 1;
    ${attribute_probe}
    if (retcode != 0 || length.value != sqllen_probe_value()
        || length.before != 0x13572468 || length.after != 0x24681357) return 2;
    #undef count_ret
    #undef size_ret
    return 0;
}
'
	os.write_file(os.join_path(root, 'native.h'), header)!
	probe := os.join_path(root, 'probe.c.v')
	os.write_file(probe, '#include "@DIR/native.h"\nfn C.mssql_sqllen_probe() i32\nfn main() { assert C.mssql_sqllen_probe() == 0 }\n')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-cc', @CCOMPILER, 'run', probe])
	assert result.exit_code == 0, result.output
	assert !row_call.contains('_cabi_out_val'), row_call
	assert !attribute_call.contains('_cabi_out_val'), attribute_call
}

fn test_orm_inline_insert_requires_a_variable() {
	root := os.join_path(os.vtmp_dir(), 'orm_inline_insert_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'into'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'orm_inline_insert' }\n")!
	os.write_file(os.join_path(root, 'into', 'product.v'), 'module into
pub struct Product {
 pub:
 id int @[primary; sql: serial]
 name string
}
')!
	os.write_file(os.join_path(root, 'main.v'), 'import imported_case

fn main() {
	insert_local()!
	imported_case.insert_imported()!
}
')!
	fixtures := {
		'local_insert.v':                  "import db.sqlite
struct Product {
	id int @[primary; sql: serial]
	name string
}
fn insert_local() ! {
	mut db := sqlite.connect(':memory:')!
	sql db { create table Product }!
	sql db { insert Product{name: 'b'} into Product }!
}
"
		'imported_case/imported_insert.v': "module imported_case

import db.sqlite
import into
pub fn insert_imported() ! {
	mut db := sqlite.connect(':memory:')!
	sql db { create table into.Product }!
	sql db { insert into.Product{name: 'b'} into into.Product }!
}
"
	}
	for name, source in fixtures {
		path := os.join_path(root, name)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, source)!
	}

	for mode in [[]string{}, ['-no-parallel']] {
		for output in [['-check'], ['-o', os.join_path(root, 'main.c')]] {
			result := os.exec([@VEXE, '-nocache', '-nocolor', ...mode, ...output, root])
			assert result.exit_code != 0, result.output
			diagnostics := result.output.split_into_lines().filter(it.contains(': error: ORM insert requires a variable'))
			for name, _ in fixtures {
				filename := os.file_name(name)
				assert diagnostics.any(it.contains('${filename}:')), '${name}, flags=${mode} ${output}: ${result.output}'
			}
		}
	}

	for name, product_type in {
		'local_insert.v':                  'Product'
		'imported_case/imported_insert.v': 'into.Product'
	} {
		inline_insert := "sql db { insert ${product_type}{name: 'b'} into ${product_type} }!"
		variable_insert := "product := ${product_type}{name: 'b'}
	sql db { insert product into ${product_type} }!
	rows := sql db { select from ${product_type} }!
	assert rows.len == 1
	assert rows[0].name == 'b'"
		os.write_file(os.join_path(root, name), fixtures[name].replace_once(inline_insert,
			variable_insert))!
	}
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', root])
	assert result.exit_code == 0, result.output
}
