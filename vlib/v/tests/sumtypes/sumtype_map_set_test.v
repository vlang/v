import json2

fn test_json2_any_free() {
	c := json2.Any(123)
	unsafe { c.free() }
	assert true
}

fn test_json2_any_free_recursive_variants() {
	arr := json2.Any([json2.Any('abc')])
	obj := json2.Any({
		'key': json2.Any('value')
	})
	unsafe {
		arr.free()
		obj.free()
	}
	assert true
}

struct RegressionReader {}

fn (mut rd RegressionReader) read_map_len() !int {
	return 1
}

fn (mut rd RegressionReader) read_string() !string {
	return 'a'
}

fn (mut rd RegressionReader) read_reply() !json2.Any {
	return json2.Any('b')
}

interface RegressionCmder {
mut:
	read_reply(mut rd RegressionReader) !
}

struct RegressionCmdableStateful {
mut:
	cmdable_stateful_function fn (mut cmd RegressionCmder) ! = unsafe { nil }
}

fn (c RegressionCmdableStateful) hello() !&RegressionMapStringAnyCmd {
	mut cmd := new_regression_map_string_any_cmd('hello')
	c.cmdable_stateful_function(mut cmd)!
	return cmd
}

struct RegressionBaseCmd {
	args []json2.Any
}

struct RegressionMapStringAnyCmd {
	RegressionBaseCmd
mut:
	val json2.Any
}

fn new_regression_map_string_any_cmd(args ...json2.Any) &RegressionMapStringAnyCmd {
	return &RegressionMapStringAnyCmd{
		RegressionBaseCmd: RegressionBaseCmd{
			args: args
		}
	}
}

fn (mut cmd RegressionMapStringAnyCmd) read_reply(mut rd RegressionReader) ! {
	n := rd.read_map_len()!
	mut new_map := map[string]json2.Any{}
	for _ in 0 .. n {
		k := rd.read_string()!
		v := rd.read_reply() or {
			if err.msg() == 'nil' {
				new_map[k] = 'nil'
				continue
			}
			return err
		}
		new_map[k] = v
	}
	cmd.val = new_map
}

@[heap]
struct RegressionConnection {
	RegressionCmdableStateful
}

fn new_regression_connection() &RegressionConnection {
	mut c := &RegressionConnection{}
	c.cmdable_stateful_function = c.process
	return c
}

fn (mut c RegressionConnection) process(mut cmd RegressionCmder) ! {
	mut rd := RegressionReader{}
	cmd.read_reply(mut rd)!
}

fn test_json2_map_assignment_to_any_inside_mut_receiver_does_not_break_cgen() {
	mut conn := new_regression_connection()
	cmd := conn.hello()!
	reply := cmd.val as map[string]json2.Any
	assert reply['a']!.str() == 'b'
}

pub type Value = f64 | []Value

fn test_no_ref() {
	mut m := map[string]Value{}
	var := Value([Value(1.0), Value(2.0), Value(3.0)])
	arr := (var as []Value)
	m['var'] = arr
	dump(m)
	if item := m['var'] {
		assert (item as []Value)[1] == Value(2.0)
	} else {
		assert false
	}
}

fn test_ref() {
	mut m := map[string]Value{}
	var := Value([Value(1.0), Value(2.0), Value(3.0)])
	arr := &(var as []Value)
	m['var'] = arr
	dump(m)
	if item := m['var'] {
		assert (item as []Value)[1] == Value(2.0)
	} else {
		assert false
	}
}
