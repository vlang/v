import os
import v.tempname

fn checker_assignment_fixture_dir() string {
	root := os.join_path(os.vtmp_dir(), 'v_checker_assignment_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	return root
}

fn checker_assignment_run_bad(name string, source string, expected string) {
	root := checker_assignment_fixture_dir()
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_${name}.v')
	os.write_file(src, source) or { panic(err) }
	bin := os.join_path(root, 'v_${name}')
	compile := os.exec([@VEXE, '${src}', '-b', 'c', '-o', bin])
	assert compile.exit_code != 0, compile.output
	assert compile.output.contains(expected), compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
}

struct CheckerAssignmentCase {
	name     string
	source   string
	expected string
}

fn checker_assignment_run_good_batch(entry CheckerAssignmentCase, cases []CheckerAssignmentCase) {
	root := checker_assignment_fixture_dir()
	defer { os.rmdir_all(root) or {} }
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for i, case in cases {
		module_name := 'fixture_${i}'
		module_dir := os.join_path(root, module_name)
		os.mkdir(module_dir) or { panic(err) }
		imports << 'import ${module_name}'
		calls << "\t\t'${case.name}' { ${module_name}.exercise(); return }"
		fixture := 'module ${module_name}\n\n' + case.source
		os.write_file(os.join_path(module_dir, 'v_${case.name}.v'), fixture.replace_once('\nfn main()',
			'\npub fn exercise()')) or { panic(err) }
	}
	main := entry.source.replace_once('\nfn main() {\n', "\nfn main() {\n\tmatch arguments()[1] {\n\t\t'${entry.name}' {}\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n")
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${imports.join('\n')}\n\n' + main) or {
		panic(err)
	}
	bin := os.join_path(root, 'program')
	compile := os.exec([@VEXE, '-b', 'c', '-o', bin, root])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	for case in [entry, ...cases] {
		run := os.exec([bin, case.name])
		assert run.exit_code == 0, '${case.name}: ${run.output}'
		assert run.output.trim_space() == case.expected, '${case.name}: expected `${case.expected}` in\n${run.output}'
	}
}

fn test_assignment_invalidates_written_lhs_smartcast() {
	checker_assignment_run_bad('bad_assignment_stale_smartcast', 'struct Foo {
	foo int
}

struct Bar {}

type Value = Bar | Foo

fn main() {
	mut x := Value(Foo{
		foo: 1
	})
	if x is Foo {
		x = Bar{}
		println(int_str(x.foo))
	}
}
',
		'field `foo` does not exist')
}

fn test_checker_assignment_runtime_fixtures() {
	// The optional assignment case uses main's Option propagation rules.
	// TextScanner keeps the cast module-qualified and the option payload pointer-bearing.
	checker_assignment_run_good_batch(CheckerAssignmentCase{'optional_assignment_and_qualified_cast', 'import strings.textscanner

type Values = []int

struct Holder {
	value  ?textscanner.TextScanner
	values ?Values
}

fn main() {
	mut first := ?int(none)
	mut second := ?int(none)
	first = 1
	second = 2
	assert first? == 1
	assert second? == 2
	copy := first
	assert copy? == first?
	holder := Holder{}
	casted := holder.value as ?textscanner.TextScanner
	assert casted == none
	if holder.values != none {
		assert holder.values ?.str() == "Values([])"
	}
	mut absent := ?map[string]string{}
	fallback := {
		"foo": "bar"
	}
	chosen := if absent != none { absent.clone() } else { fallback }
	assert absent == none
	assert chosen.len == 1
	println("ok")
}
', 'ok'}, [
		CheckerAssignmentCase{'enum_alias_short_value_cast', 'enum Number {
	one = 1
	two
}

type NumberAlias = Number

fn main() {
	value := NumberAlias(.two)
	assert value == .two
	println(value)
}
', 'two'},
		CheckerAssignmentCase{'append_alias_capturing_fn_literal', 'fn main() {
	x := 1
	f := fn [x] () int {
		return x
	}
	mut callbacks := []fn () int{}
	callbacks << f
	println(int_str(callbacks[0]()))
}
', '1'},
		CheckerAssignmentCase{'append_direct_capturing_fn_literal', 'fn main() {
	x := 1
	mut callbacks := []fn () int{}
	callbacks << fn [x] () int {
		return x
	}
	println(int_str(callbacks[0]()))
}
', '1'},
		CheckerAssignmentCase{'field_assign_direct_capturing_fn_literal', 'struct Holder {
mut:
	cb fn () int
}

fn plain() int {
	return 0
}

fn main() {
	x := 1
	mut holder := Holder{
		cb: plain
	}
	holder.cb = fn [x] () int {
		return x
	}
	println(int_str(holder.cb()))
}
', '1'},
		CheckerAssignmentCase{'field_assign_alias_capturing_fn_literal', 'struct Holder {
mut:
	cb fn () int
}

fn plain() int {
	return 0
}

fn main() {
	x := 1
	f := fn [x] () int {
		return x
	}
	mut holder := Holder{
		cb: plain
	}
	holder.cb = f
	println(int_str(holder.cb()))
}
', '1'},
		CheckerAssignmentCase{'index_assign_capturing_fn_literal', 'fn plain() int {
	return 0
}

fn main() {
	x := 1
	mut callbacks := [plain]
	callbacks[0] = fn [x] () int {
		return x
	}
	println(int_str(callbacks[0]()))
}
', '1'},
		// Bindings with the same name in sibling blocks must resolve to the
		// declaration in their own block.
		CheckerAssignmentCase{'capturing_fn_literal_then_plain_fn', 'fn plain() int {
	return 2
}

fn main() {
	x := 1
	mut callbacks := []fn () int{}
	{
		f := fn [x] () int {
			return x
		}
		callbacks << f
	}
	{
		f := plain
		callbacks << f
	}
	assert callbacks[0]() == 1
	assert callbacks[1]() == 2
	println("ok")
}
', 'ok'},
		CheckerAssignmentCase{'plain_fn_then_capturing_fn_literal', 'fn plain() int {
	return 2
}

fn main() {
	x := 1
	mut callbacks := []fn () int{}
	{
		f := plain
		callbacks << f
	}
	{
		f := fn [x] () int {
			return x
		}
		callbacks << f
	}
	assert callbacks[0]() == 2
	assert callbacks[1]() == 1
	println("ok")
}
', 'ok'},
	])
}
