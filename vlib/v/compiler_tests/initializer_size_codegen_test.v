import os
import v.cmdexec

// The data of `v.reflection` is thousands of registrations with nested literals. In one function
// they took Clang 6 seconds without optimization, and 15 with -O3.
fn test_reflection_data_is_not_in_one_function() {
	root := os.join_path(os.vtmp_dir(), 'reflection_vinit_size_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import v.reflection

@[marked]
fn marked(a int, b string) !string { return b + a.str() }

struct Part { x int @[json: "y"] }

enum Kind { one two }

type Any = Part | Kind | int

fn main() {
	println(reflection.get_funcs().filter(it.name == "marked" && it.args.len == 2).len)
	println(reflection.get_structs().filter(it.name == "Part").len)
	println(reflection.get_enums().filter(it.name == "Kind").len)
	println(reflection.get_sum_types().filter(it.name == "Any").len)
	println(reflection.get_modules().map(it.name).contains("builtin"))
}
')!
	generated := os.join_path(root, 'main.c')
	codegen := cmdexec.run(@VEXE, ['-nocache', '-o', generated, source])
	assert codegen.exit_code == 0, codegen.output
	mut largest := 0
	mut size := 0
	mut pieces := 0
	for line in os.read_lines(generated)! {
		if line.len > 0 && !line[0].is_space() {
			size = 0
			if line.starts_with('void _v_reflection_data_') && line.ends_with(') {') {
				pieces++
			}
		}
		size += line.len
		if size > largest {
			largest = size
		}
	}
	assert pieces > 10
	// The largest registration is one of a type with many methods.
	assert largest < 200_000, largest.str()
	mut modes := [[]string{}, ['-parallel-cc']]
	$if !windows {
		modes << [['-cc', 'cc']]
	}
	for mode in modes {
		program := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
		mut args := ['-nocache']
		args << mode
		args << ['-o', program, source]
		built := cmdexec.run(@VEXE, args)
		assert built.exit_code == 0, '${mode}: ${built.output}'
		ran := cmdexec.run(program, [])
		assert ran.exit_code == 0, '${mode}: ${ran.output}'
		assert ran.output.trim_space().split_into_lines() == ['1', '1', '1', '1', 'true'], '${mode}: ${ran.output}'
	}
}

// Keep the memo's initialization compact: expanding all 2048 CallInfo defaults
// into one C function makes an optimized parallel self-build spend minutes there.
fn test_body_resolve_memo_initializer_stays_compact() {
	root := os.join_path(os.vtmp_dir(), 'body_resolve_memo_codegen_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import v.flat
import v.types

fn main() {
	ast := flat.FlatAst.new()
	checker := types.TypeChecker.new(&ast)
	checker.arm_body_resolve_memo(0, 0)
}
')!
	c_path := os.join_path(root, 'main.c')
	build := os.exec([@VEXE, '-nocache', '-gc', 'none', '-o', c_path, source])
	assert build.exit_code == 0, build.output
	generated := os.read_file(c_path)!
	mut body := ''
	for line in generated.split_into_lines() {
		if line.starts_with('void types__TypeChecker__arm_body_resolve_memo(')
			&& line.ends_with(' {') {
			body = generated.all_after(line).all_before('\n}')
			break
		}
	}
	assert body.len > 0, 'missing arm_body_resolve_memo definition'
	assert body.len < 16 * 1024, 'memo initializer generated ${body.len} bytes of C'
}
