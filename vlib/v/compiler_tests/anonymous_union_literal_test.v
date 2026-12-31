import os

fn check_anonymous_union_source(name string, source string) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'anonymous_union_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	return os.exec([@VEXE, '-o', os.join_path(dir, 'main.c'), file])
}

const anonymous_union_box = 'struct Box {
	value union {
		number int
		flag bool
	}
}
'

const anonymous_union_rejections = {
	'multiple':          anonymous_union_box + 'fn main() {
	_ = Box{value: union {number: 1, flag: true}}
}
'
	'type':              anonymous_union_box + 'fn main() {
	_ = Box{value: union {number: "incorrect"}}
}
'
	'unknown':           anonymous_union_box + 'fn main() {
	_ = Box{value: union {missing: 1}}
}
'
	'struct':            'struct Box {
	value struct { number int }
}
fn main() {
	_ = Box{value: union {number: 1}}
}
'
	'inferred_multiple': 'fn main() {
	_ = union {number: 1, flag: true}
}
'
	'nominal':           'union AnonUnion_User {number int}
struct Box {value union {number u64, other [32]u8}}
fn main() { _ = Box{value: AnonUnion_User{number: 7}} }
'
}

struct AnonymousUnionBatch {
mut:
	result ?os.Result
}

const anonymous_union_batch = &AnonymousUnionBatch{}

// Tests run sequentially. Build on first use so each test can also run alone.
fn (mut batch AnonymousUnionBatch) compile() !os.Result {
	if result := batch.result {
		return result
	}
	dir := os.join_path(os.vtmp_dir(), 'anonymous_union_batch_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// Isolate the Box declarations and keep AnonUnion_User in the main module.
	mut imports := []string{}
	for name, source in anonymous_union_rejections {
		if name == 'nominal' {
			continue
		}
		mod := 'case_${name}'
		os.mkdir(os.join_path(dir, mod))!
		os.write_file(os.join_path(dir, mod, '${mod}.v'), 'module ${mod}\n\n${source}')!
		imports << 'import ${mod} as _'
	}
	os.write_file(os.join_path(dir, 'main.v'), 'module main\n${imports.join('\n')}\n\n' + anonymous_union_rejections['nominal'])!
	result := os.exec([@VEXE, '-nocolor', '-o', os.join_path(dir, 'main.c'), dir])
	batch.result = result
	return result
}

fn check_anonymous_union_rejection(name string, expected string) ! {
	// Custom flags may limit diagnostics or change module resolution.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		result := check_anonymous_union_source(name, anonymous_union_rejections[name])
		assert result.exit_code != 0, result.output
		assert result.output.contains(expected), result.output
		return
	}
	mut batch := anonymous_union_batch
	result := batch.compile()!
	assert result.exit_code != 0, result.output
	file := if name == 'nominal' { 'main.v' } else { 'case_${name}.v' }
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	assert errors.any(it.contains('${file}:') && it.all_after(': error: ').contains(expected)), '${file}: expected ${expected}\n${result.output}'
}

fn test_anonymous_union_literal_rejects_multiple_active_members() {
	check_anonymous_union_rejection('multiple', 'can have only one field initialised')!
}

fn test_anonymous_union_literal_checks_declared_member_types() {
	check_anonymous_union_rejection('type', 'expected `int`')!
}

fn test_anonymous_union_literal_rejects_unknown_members() {
	check_anonymous_union_rejection('unknown', 'unknown field `missing`')!
}

fn test_anonymous_union_literal_cannot_initialize_an_anonymous_struct() {
	check_anonymous_union_rejection('struct', 'cannot assign to field `value`')!
}

fn test_inferred_anonymous_union_rejects_multiple_active_members() {
	check_anonymous_union_rejection('inferred_multiple', 'can have only one field initialised')!
}

fn test_inferred_anonymous_union_reads_require_unsafe() {
	result := check_anonymous_union_source('unsafe', 'fn main() {
	value := union {number: 1}
	println(value.number)
}
')
	assert result.exit_code == 0, result.output
	assert result.output.contains('reading a union field (or its address) requires `unsafe`'), result.output
}

fn test_named_union_with_an_anonymous_prefix_keeps_its_nominal_type() {
	check_anonymous_union_rejection('nominal', 'not `AnonUnion_User`')!
}

// test_anonymous_union_literals_can_be_written_as_c builds the run test of anonymous unions to
// C only. Code generation then reads the names of the unions the transform declared, and the
// map that holds them must not stay in the memory of a stage that is freed before that.
fn test_anonymous_union_literals_can_be_written_as_c() {
	dir := os.join_path(os.vtmp_dir(), 'anonymous_union_c_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(os.dir(os.dir(@FILE)), 'tests', 'unions', 'anonymous_union_literal_test.v')
	result := os.exec([@VEXE, '-o', os.join_path(dir, 'main.c'), source])
	assert result.exit_code == 0, result.output
}
