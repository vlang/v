import os

// With -autofree, an `or` block that only reads `err` frees it when every error that the
// called function returns is new: an interpolated message, an error struct, an error that
// helper functions build, or one that a method returns or propagates.
const autofree_or_fresh_error_callee_source = "module main

struct Name {
	schema string
	column string
}

struct NoColumn {
	Error
	name Name
}

fn (e NoColumn) msg() string {
	return 'no column \${e.name.column}'
}

fn name_of(schema string, column string) Name {
	return Name{
		schema: schema
		column: column
	}
}

fn no_column(schema string, column string) IError {
	return NoColumn{
		name: name_of(schema, column)
	}
}

fn interp(i int) !int {
	if i % 2 == 1 {
		return error('odd \${i}')
	}
	return i
}

fn custom(i int) !int {
	if i % 2 == 1 {
		return NoColumn{
			name: Name{'s'.repeat(i), 'c'.repeat(i)}
		}
	}
	return i
}

struct Table {
	schema  string
	columns []string
}

fn (t Table) column(name string) !int {
	for i, column in t.columns {
		if column == name {
			return i
		}
	}
	return no_column(t.schema, name)
}

fn propagate(t Table, name string) !int {
	return t.column(name)! + 1
}

struct Holder {
	err IError
}

const shared_error = error('shared')

fn with_message(message string) !int {
	return error(message)
}

fn with_holder(h Holder) !int {
	return h.err
}

fn with_param(e IError) !int {
	return e
}

fn main() {
	t := Table{'s'.repeat(2), ['a'.repeat(1), 'b'.repeat(1)]}
	mut n := 0
	eprintln('BEGIN interp')
	for i in 0 .. 4 {
		n += interp(i) or { 0 }
	}
	eprintln('END interp')
	eprintln('BEGIN custom')
	for i in 0 .. 4 {
		n += custom(i) or { 0 }
	}
	eprintln('END custom')
	eprintln('BEGIN method')
	for name in ['a', 'x', 'b', 'y'] {
		n += t.column(name) or { 10 }
	}
	eprintln('END method')
	eprintln('BEGIN propagate')
	for name in ['a', 'x'] {
		n += propagate(t, name) or { 0 }
	}
	eprintln('END propagate')
	// These errors belong to someone else, so they must not be freed.
	message := 'm'.repeat(3)
	h := Holder{error('held'.repeat(2))}
	e := error('param'.repeat(2))
	for _ in 0 .. 2 {
		n += with_message(message) or { 1 }
		n += with_holder(h) or { 1 }
		n += with_param(e) or { 1 }
		n += (fn () !int {
			return shared_error
		})() or { 1 }
	}
	assert message == 'mmm'
	assert h.err.msg() == 'heldheld'
	assert e.msg() == 'paramparam'
	assert shared_error.msg() == 'shared'
	assert n == 2 + 2 + 21 + 1 + 8
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_or_fresh_error_callee() {
	root := os.join_path(os.vtmp_dir(), 'autofree_or_fresh_error_callee_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_or_fresh_error_callee_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['interp', 'custom', 'method', 'propagate'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
