import arrays.parallel
import os

const generic_borrowed_slice_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn get_last[T](arr &[]T) !T {
	return if arr.len > 0 { arr.last() } else { error('empty') }
}

fn main() {
	arr := [Resource{id: 7}]
	got := get_last[Resource](&arr) or { panic(err) }
	println(got.id)
}
"

const generic_stack_rejection_source = r"import datatypes

struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn main() {
	mut s := datatypes.Stack[Resource]{}
	s.push(Resource{id: 7})
	got := s.peek() or { panic(err) }
	println(got.id)
}
"

const generic_borrowed_slice_cloneable_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn (mut r Resource) clone() Resource {
	return Resource{id: r.id}
}

fn get_last[T](arr &[]T) !T {
	return if arr.len > 0 { arr.last() } else { error('empty') }
}

fn main() {
	arr := [Resource{id: 7}]
	got := get_last[Resource](&arr) or { panic(err) }
	assert got.id == 7
	println('ok')
}
"

const slice_compiler_args = [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
	'none', '-ownership']
const slice_modes = [['-no-parallel'], []string{}]

fn run_slice_commands(commands [][]string) []os.Result {
	return parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
}

// A generic function returning T from a borrowed slice must report the same
// missing-clone diagnostic as a non-generic function instead of compiling and
// returning a zero placeholder (#34607).
fn test_ownership_generic_borrowed_slice_return_is_rejected() {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_borrowed_slice_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut commands := [][]string{}
	for fixture, source in {
		'generic_fn': generic_borrowed_slice_rejection_source
		'stack_peek': generic_stack_rejection_source
	} {
		path := os.join_path(root, '${fixture}.v')
		os.write_file(path, source)!
		for mode in slice_modes {
			output := os.join_path(root, '${fixture}_${commands.len}')
			command := [...slice_compiler_args, ...mode, '-o', output, path]
			commands << command
		}
	}
	for i, out in run_slice_commands(commands) {
		assert out.exit_code != 0, '${commands[i]}: expected compilation to fail'
		assert out.output.contains('cannot return an independent array element: `Resource` requires ownership destruction but has no `clone()` method'), '${commands[i]}: ${out.output}'
	}
}

fn test_ownership_generic_borrowed_slice_return_with_clone_works() {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_borrowed_slice_clone_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, generic_borrowed_slice_cloneable_source)!
	mut commands := [][]string{}
	for mode in slice_modes {
		output := os.join_path(root, 'program_${commands.len}')
		command := [...slice_compiler_args, ...mode, '-o', output, 'run', path]
		commands << command
	}
	for i, out in run_slice_commands(commands) {
		mode := slice_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${mode}: ${out.output}'
	}
}
