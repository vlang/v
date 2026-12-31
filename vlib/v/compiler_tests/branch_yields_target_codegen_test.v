// vtest ownership
import os
import v.cmdexec

// The branch that gives back the assigned variable is copied, and only that one. These tests
// read the C that the compiler writes, because a copy that is left out, or made where it is not
// needed, changes no value: the other test measures the allocations of the shapes it runs.
const common_functions = "
fn mk(n int) string {
	return 'v' + n.str()
}

fn pass(s string) string {
	return s
}

fn fail(n int) !string {
	if n > 100 {
		return error('big')
	}
	return mk(n)
}

// The branch gives back the variable that the assignment replaces.
fn or_target(n int) string {
	mut s := mk(n)
	s = fail(n + 200) or { s }
	return s
}

// Every branch gives back another variable, so the result moves it and copies nothing.
fn other_target(n int) string {
	mut t := mk(n)
	s := mk(n + 1)
	t = if n > 3 { s } else { s }
	return t
}

// The assignment replaces a field, and the branch gives back a local of the same name.
fn field_target(n int) string {
	mut w := Wrapper{
		s: mk(n)
	}
	s := mk(n + 1)
	w.s = if n > 3 { s } else { s }
	return w.s
}

struct Wrapper {
mut:
	s string
}

fn array_target(n int) []string {
	mut a := [mk(n)]
	a = if n > 3 { a } else { [mk(n + 1)] }
	return a
}

// The call copies its string argument, so its result is stored as it is.
fn map_string_call_branch(n int) string {
	mut m := map[string]string{}
	m['k'] = mk(n)
	m['k'] = if n > 3 { pass(m['k']) } else { mk(n) }
	return m['k']
}

// The branch gives back another variable, so the map element is not copied again.
fn map_other_arg(n int) string {
	mut m := map[string]string{}
	m['k'] = mk(n)
	other := mk(n + 1)
	m['k'] = if n > 3 { pass(other) } else { mk(n) }
	return m['k']
}
"

const common_calls = 'println(or_target(1) + other_target(1) + field_target(1) + array_target(1)[0] +
		map_string_call_branch(1) + map_other_arg(1))'

const source_ownership = common_functions + '
fn main() {
	${common_calls}
}
'

// source_autofree holds the shapes that strict ownership refuses: a branch that gives back an
// element the call returns as it is, and a function that frees by hand.
const source_autofree = common_functions + "
fn pass_ints(a []int) []int {
	return a
}

// The call returns its argument as it is, so the stored element must be a copy.
fn map_call_branch(n int) []int {
	mut m := map[string][]int{}
	m['k'] = [n]
	m['k'] = if n > 3 { pass_ints(m['k']) } else { [n + 1] }
	return m['k']
}

// The branch is the element itself, so the stored element must be a copy.
fn map_index_branch(n int) string {
	mut m := map[string]string{}
	m['k'] = mk(n)
	m['k'] = if n > 3 { m['k'] } else { mk(n) }
	return m['k']
}

@[manualfree]
fn manual_map(n int) string {
	mut m := map[string]string{}
	m['k'] = mk(n)
	m['k'] = if n > 3 { m['k'] } else { mk(n) }
	return m['k']
}

fn main() {
	${common_calls}
	println(map_call_branch(1).str() + map_index_branch(1) + manual_map(1))
}
"

struct BranchCode {
mut:
	lines_by_mode map[string][]string
}

const branch_code = &BranchCode{}

// Tests run sequentially. Compile once per requested mode.
fn shared_c(mode string) []string {
	mut code := branch_code
	if mode !in code.lines_by_mode {
		program := if mode == 'autofree' { source_autofree } else { source_ownership }
		code.lines_by_mode[mode] = c_of(mode, program)
	}
	return code.lines_by_mode[mode]
}

// c_of compiles `program` in `mode` and returns the generated C lines.
fn c_of(mode string, program string) []string {
	root := os.join_path(os.vtmp_dir(), 'branch_yields_target_c_${os.getpid()}_${mode}_${program.len}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.c.v')
	os.write_file(main_file, program) or { panic(err) }
	out := os.join_path(root, 'out.c')
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-${mode}', '-gc', 'none', '-o',
		out, main_file], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert res.exit_code == 0, '${mode}: ${res.output}'
	c := os.read_file(out) or { panic(err) }
	return c.split_into_lines()
}

// body returns the C of the function `name` of the program.
fn body(lines []string, name string) string {
	prefixed := ' main__${name}('
	plain := ' ${name}('
	for i, line in lines {
		if line.ends_with('{') && (line.contains(prefixed) || line.contains(plain)) {
			mut end := i
			for end < lines.len && lines[end] != '}' {
				end++
			}
			return lines[i..end].join('\n')
		}
	}
	assert false, 'no C function for ${name}'
	return ''
}

fn test_autofree_copies_the_branch_that_gives_back_the_target_and_no_other() {
	c := shared_c('autofree')
	assert body(c, 'or_target').contains('string__clone(s)')
	assert !body(c, 'other_target').contains('string__clone(s)')
	assert !body(c, 'field_target').contains('string__clone(s)')
}

fn test_autofree_copies_a_map_element_that_a_branch_gives_back() {
	c := shared_c('autofree')
	// A call that returns its argument as it is hands the element over, and so does the element.
	assert body(c, 'map_call_branch').contains('__borrowed_clone_source')
	assert body(c, 'map_index_branch').contains('string__clone(')
	// A function that frees by hand is left as written. The same C comes out without the
	// manualfree clause, so this line pins the result, not that clause.
	assert !body(c, 'manual_map').contains('string__clone(')
}

fn test_autofree_does_not_copy_the_result_of_a_call_that_copies_its_argument() {
	c := shared_c('autofree')
	assert !body(c, 'map_string_call_branch').contains('__borrowed_clone_source')
}

fn test_strict_ownership_makes_no_branch_copy() {
	c := shared_c('ownership')
	assert !body(c, 'map_string_call_branch').contains('__borrowed_clone_source')
	assert !body(c, 'array_target').contains('__derived_clone_array')
	assert !body(c, 'or_target').contains('string__clone(s)')
}

fn test_strict_ownership_does_not_copy_a_map_value_that_a_call_gets_from_another_variable() {
	c := shared_c('ownership')
	assert !body(c, 'map_other_arg').contains('string__clone(__if_val')
}
