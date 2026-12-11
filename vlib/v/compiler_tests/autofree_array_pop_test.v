import os
import v.tempname

const autofree_array_pop_source = 'import strings

struct Item {
	name string
}

fn pop_string() {
	mut values := []string{}
	values << 3.str()
	value := values.pop()
	assert value == "3"
	assert values.len == 0
}

fn pop_left_string() {
	mut values := ["first".clone(), "second".clone()]
	value := values.pop_left()
	assert value == "first"
	assert values.len == 1
	assert values[0] == "second"
}

fn pop_struct() {
	mut values := [Item{"payload".clone()}]
	value := values.pop()
	assert value.name == "payload"
}

fn pop_named_string() {
	source := "named".clone()
	{
		mut values := [source]
		value := values.pop()
		assert value == "named"
	}
	assert source == "named"
}

fn return_popped() string {
	mut values := ["returned".clone()]
	return values.pop()
}

fn call_return_popped() {
	value := return_popped()
	assert value == "returned"
}

fn consume(value string) int {
	return value.len
}

fn pop_temporary() {
	mut values := ["value".clone()]
	assert consume(values.pop()) == 5
	assert values.len == 0
}

fn pop_into_builder() {
	mut values := ["value".clone()]
	mut builder := strings.new_builder(16)
	builder.write_string(values.pop())
	assert builder.len == 5
	assert values.len == 0
	// The builder is no longer used and owns its backing storage.
	unsafe { builder.free() }
}

fn main() {
	eprintln("BEGIN temporary")
	pop_temporary()
	eprintln("END temporary")
	eprintln("BEGIN builder")
	pop_into_builder()
	eprintln("END builder")
	eprintln("BEGIN pop")
	pop_string()
	eprintln("END pop")
	eprintln("BEGIN left")
	pop_left_string()
	eprintln("END left")
	eprintln("BEGIN struct")
	pop_struct()
	eprintln("END struct")
	eprintln("BEGIN named")
	pop_named_string()
	eprintln("END named")
	eprintln("BEGIN return")
	call_return_popped()
	eprintln("END return")
}
'

fn test_autofree_array_pop_transfers_the_removed_element() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_pop_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_pop_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-b', 'c', '-nocache', '-autofree', '-gc', 'none', '-d', 'trace_free',
			'-no-retry-compilation', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		for region, expected in {
			'temporary': 2
			'builder':   3
			'pop':       2
			'left':      3
			'struct':    2
			'named':     3
			'return':    2
		} {
			assert result.output.contains('BEGIN ${region}\n'), result.output
			assert result.output.contains('END ${region}\n'), result.output
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
