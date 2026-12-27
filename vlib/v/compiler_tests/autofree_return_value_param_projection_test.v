// vtest ownership
import os
import v.cmdexec

const autofree_return_value_param_projection_source = 'import os

struct ReturnName {
	col string
}

struct ReturnColumn {
	name ReturnName
	def  ?&ReturnName
}

struct ReturnTable {
	columns []ReturnColumn
	first   ReturnColumn
}

fn (t ReturnTable) return_receiver_element() ReturnColumn {
	return t.columns[0]
}

fn (t ReturnTable) return_receiver_element_result(name string) !ReturnColumn {
	if t.columns.len > 0 && name == t.columns[0].name.col {
		return t.columns[0]
	}
	return error("no column " + name)
}

fn (t ReturnTable) return_receiver_field() ReturnColumn {
	return t.first
}

fn return_parameter_nested_field(t ReturnTable) ReturnName {
	return (t.columns[0]).name
}

fn return_owned_local(n int) ReturnName {
	c := ReturnColumn{
		name: ReturnName{"local".repeat(n)}
	}
	return c.name
}

fn show(t &ReturnTable) ! {
	a := t.return_receiver_element()
	b := t.return_receiver_element_result("a")!
	c := t.return_receiver_field()
	d := return_parameter_nested_field(*t)
	println(a.name.col + " " + b.name.col + " " + c.name.col + " " + d.col)
}

fn main() {
	t := &ReturnTable{
		columns: [ReturnColumn{
			name: ReturnName{"a".repeat(os.args.len)}
		}]
		first:   ReturnColumn{
			name: ReturnName{"f".repeat(os.args.len)}
		}
	}
	show(t)!
	show(t)!
	println(t.columns[0].name.col + " " + t.first.name.col)
	println(return_owned_local(1).col)
}
'

fn autofree_return_value_param_projection_body(code string, name string) string {
	mut active := false
	mut lines := []string{}
	for line in code.split_into_lines() {
		if !active {
			if line.starts_with(' ') || line.starts_with('\t')
				|| !line.contains('${name}(') || !line.ends_with('{') {
				continue
			}
			active = true
		}
		lines << line
		if line == '}' {
			return lines.join('\n')
		}
	}
	panic('missing generated function definition: ${name}')
}

fn test_autofree_clones_returned_projections_of_value_parameters() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_value_param_projection_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	plain_c := os.join_path(root, 'plain.c')
	program := os.join_path(root, 'autofree')
	os.write_file(source, autofree_return_value_param_projection_source)!
	env := {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	}
	plain_job := spawn cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-o',
		plain_c, source], '', env)
	// All five functions run in the fixture, so inspect the C from that build.
	run := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-autofree', '-gc', 'none', '-b',
		'c', '-o', program, 'run', source], '', env)
	plain := plain_job.wait()
	assert plain.exit_code == 0, plain.output
	assert run.exit_code == 0, run.output
	for autofree in [false, true] {
		context := 'autofree=${autofree}'
		code := os.read_file(if autofree { program + '.c' } else { plain_c })!
		// The caller owns and drops these results, while the parameter only borrows
		// the caller's storage, so each returned projection needs its own copy.
		for name in ['return_receiver_element', 'return_receiver_element_result',
			'return_receiver_field', 'return_parameter_nested_field'] {
			body := autofree_return_value_param_projection_body(code, name)
			if autofree {
				assert body.contains('string__clone('), '${context} ${name}: ${body}'
			} else {
				assert !body.contains('string__clone('), '${context} ${name}: ${body}'
			}
		}
		// A field of an owned local still transfers its storage.
		owned_body := autofree_return_value_param_projection_body(code, 'return_owned_local')
		assert !owned_body.contains('string__clone('), '${context}: ${owned_body}'
	}
	assert run.output.trim_space().split_into_lines() == ['a a f a', 'a a f a', 'a f', 'local']
}
