import os

// A module can have a function with the name of a C function, such as `os.getenv`. With -autofree,
// the caller must still free an argument that this function only reads.
const autofree_c_function_name_module = 'module texts

fn C.strtol(s &char, end &&char, base i32) i64

pub fn strtol(s string) int {
	return s.len
}

pub fn other(s string) int {
	return s.len
}

pub fn use() i64 {
	return unsafe { C.strtol(c"5", nil, 10) }
}
'

const autofree_c_function_name_main = "import texts

fn main() {
	assert texts.use() == 5
	mut total := 0
	eprintln('BEGIN')
	for i in 0 .. 3 {
		total += texts.strtol('text \${i}')
		total += texts.other('text \${i}')
	}
	eprintln('END')
	assert total == 36
	println('ok')
}
"

fn test_autofree_frees_the_argument_of_a_function_with_the_name_of_a_c_function() {
	root := os.join_path(os.vtmp_dir(), 'autofree_c_function_name_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'texts')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'names'\n}\n") or { panic(err) }
	os.write_file(os.join_path(root, 'texts', 'texts.c.v'), autofree_c_function_name_module) or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), autofree_c_function_name_main) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			root])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
