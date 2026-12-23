import os
import v.tempname

fn test_c_identifier_hygiene_for_escaped_names_unix_and_main_const() {
	root := os.join_path(os.vtmp_dir(), 'v_c_identifier_hygiene_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_c_identifier_hygiene_input.v')
	os.write_file(src, 'const block_size = 4

struct Token {
mut:
	@type int
	unix i64
	block_size int
	typeof int
}

enum Kind {
	@asm
	end
}

enum Header {
	authority
	content_type
	authorization
}

struct Locker {
	n int
}

fn (locker Locker) lock() int {
	return locker.n + 4
}

fn header_count(headers map[Header]string) int {
	return headers.len
}

fn value_args(item &Token, text &string) int {
	return item.typeof + text.len
}

fn bump(unix i64) i64 {
	return unix + 1
}

fn access(x int) int {
	return x + 11
}

fn read() int {
	return 13
}

fn close() int {
	return 14
}

fn fabs(x int) int {
	return x + 15
}

fn rewrite(mut item Token, unix i64) {
	item.@type = item.@type + 1
	item.unix = unix + item.unix
}

fn main() {
	mut @type := 1
	mut @true := 6
	mut @false := 7
	mut stdin := 8
	mut stderr := 9
	mut stdout := 10
	mut unix := i64(2)
	mut item := Token{
		@type: @type
		unix: unix
		block_size: block_size
		typeof: 12
	}
	item.@type += 3
	item.unix = bump(item.unix)
	rewrite(mut item, 5)
	item.block_size = block_size
	mut block_size := 1
	println(int_str(access(item.@type + @true + @false + stdin + stderr + stdout + int(item.unix) + item.block_size + item.typeof + int(Kind.@asm) + block_size) + read() + close() + fabs(1)))
	println(int_str(header_count({
		.authority: "example.com"
		.content_type: "application/json"
		.authorization: "secret"
	})))
	println(int_str(Locker{n: 1}.@lock()))
	item_ref := &item
	label := "abc"
	label_ref := &label
	println(int_str(value_args(item_ref, label_ref)))
}
') or {
		panic(err)
	}
	bin := os.join_path(root, 'v_c_identifier_hygiene_input')
	csym_src := os.join_path(root, 'v_c_identifier_hygiene_csym.v')
	os.write_file(csym_src, 'fn C.unix(i64) i64

fn main() {
	println(int_str(int(C.unix(10))))
}
') or {
		panic(err)
	}
	csym_c := os.join_path(root, 'v_c_identifier_hygiene_csym.c')

	mut commands := [[@VEXE, src, '-b', 'c', '-o', bin], [@VEXE, csym_src, '-b', 'c', '-o', csym_c]]
	objc_bin := os.join_path(root, 'v_c_identifier_hygiene_objc')
	$if macos {
		objc_src := os.join_path(root, 'v_c_identifier_hygiene_objc.m')
		os.write_file(objc_src,
			'#include <Cocoa/Cocoa.h>\n\nint v_point_sum(main__V3PointUnique p) {\n\treturn p.x + 1;\n}\n') or {
			panic(err)
		}
		objc_v := os.join_path(root, 'v_c_identifier_hygiene_objc.v')
		os.write_file(objc_v,
			'#flag darwin -fobjc-arc\n#flag darwin -framework Cocoa\n#include "${objc_src}"\n\nstruct V3PointUnique {\n\tx int\n}\n\nfn C.v_point_sum(V3PointUnique) int\n\nfn main() {\n\tprintln(int_str(C.v_point_sum(V3PointUnique{x: 8})))\n}\n') or {
			panic(err)
		}
		commands << [@VEXE, objc_v, '-b', 'c', '-o', objc_bin]
	}
	mut jobs := []thread os.Result{}
	for command in commands {
		jobs << spawn os.exec(command)
	}
	results := jobs.wait()
	compile := results[0]
	assert compile.exit_code == 0, compile.output

	c_code := os.read_file(bin + '.c') or { panic(err) }
	assert !c_code.contains('@type'), c_code
	assert !c_code.contains('i64 unix'), c_code
	assert !c_code.contains('.unix'), c_code
	assert !c_code.contains('->unix'), c_code
	assert !c_code.contains('#define block_size'), c_code
	assert c_code.contains('i64 v_unix'), c_code
	assert c_code.contains('i64 _v_true'), c_code
	assert c_code.contains('i64 _v_false'), c_code
	assert c_code.contains('i64 __internal_symbol_local_v_stdin'), c_code
	assert c_code.contains('i64 __internal_symbol_local_v_stderr'), c_code
	assert c_code.contains('i64 __internal_symbol_local_v_stdout'), c_code
	// main functions named like declared C functions keep the module prefix, so
	// they cannot collide with the libc prototypes.
	assert c_code.contains('i64 main__access(i64 x)'), c_code
	assert c_code.contains('i64 main__read(void)'), c_code
	assert c_code.contains('i64 main__close(void)'), c_code
	assert c_code.contains('i64 main__fabs(i64 x)'), c_code
	assert !c_code.contains('i64 access('), c_code
	assert !c_code.contains('i64 read('), c_code
	assert !c_code.contains('i64 close('), c_code
	assert !c_code.contains('i64 fabs('), c_code
	assert c_code.contains('i64 v_typeof'), c_code
	assert c_code.contains('Kind___v_asm'), c_code
	assert c_code.contains('.v_unix'), c_code
	assert c_code.contains('->v_unix'), c_code
	assert c_code.contains('#define main__block_size'), c_code
	assert c_code.contains('.block_size = main__block_size'), c_code

	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '124\n3\n5\n15'

	csym_compile := results[1]
	assert csym_compile.exit_code == 0, csym_compile.output
	csym_code := os.read_file(csym_c) or { panic(err) }
	assert csym_code.contains('unix(10)'), csym_code
	assert !csym_code.contains('v_unix(10)'), csym_code
	assert !csym_code.contains('C.unix'), csym_code

	$if macos {
		objc_compile := results[2]
		assert objc_compile.exit_code == 0, objc_compile.output
		objc_code := os.read_file(objc_bin + '.c') or { panic(err) }
		type_pos := objc_code.index('struct main__V3PointUnique {') or { -1 }
		assert type_pos >= 0, objc_code
		// Objective-C source bodies are compiled in a separate native unit.
		assert !objc_code.contains('int v_point_sum(main__V3PointUnique p) {'), objc_code
		objc_run := os.exec([objc_bin])
		assert objc_run.exit_code == 0, objc_run.output
		assert objc_run.output.trim_space() == '9'
	}
}
