import os

const generic_borrowed_slice_rejection_source = r"struct Resource implements Drop {
	id int
}

fn (mut r Resource) drop() {}

fn get_last[T](arr &[]T) !T {
	return if arr.len > 0 { arr.last() } else { error('empty') }
}

fn check_slice() {
	arr := [Resource{id: 7}]
	got := get_last[Resource](&arr) or { panic(err) }
	println(got.id)
}
"

const generic_stack_rejection_source = r"import datatypes

struct StackResource implements Drop {
	id int
}

fn (mut r StackResource) drop() {}

fn check_stack() {
	mut s := datatypes.Stack[StackResource]{}
	s.push(StackResource{id: 7})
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
	mut jobs := []thread os.Result{cap: commands.len}
	for command in commands {
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

fn check_slice_rejections(source string, types []string) ! {
	root := os.join_path(os.vtmp_dir(), 'ownership_generic_borrowed_slice_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, source)!
	mut commands := [][]string{}
	for mode in slice_modes {
		output := os.join_path(root, 'program_${commands.len}')
		command := [...slice_compiler_args, ...mode, '-o', output, path]
		commands << command
	}
	for i, out in run_slice_commands(commands) {
		assert out.exit_code != 0, '${commands[i]}: expected compilation to fail'
		for name in types {
			assert out.output.contains('cannot return an independent array element: `${name}` requires ownership destruction but has no `clone()` method'), '${commands[i]}: ${out.output}'
		}
	}
}

// A generic function returning T from a borrowed slice must report the same
// missing-clone diagnostic as a non-generic function instead of compiling and
// returning a zero placeholder (#34607).
fn test_ownership_generic_borrowed_slice_return_is_rejected() {
	flags := os.getenv('VFLAGS')
	// A diagnostic limit can suppress the second error in a shared build.
	if flags.contains('-message-limit') || flags.contains('-Wfatal-errors') {
		slice_source := generic_borrowed_slice_rejection_source + '\nfn main() { check_slice() }'
		stack_source := generic_stack_rejection_source + '\nfn main() { check_stack() }'
		check_slice_rejections(slice_source, ['Resource'])!
		check_slice_rejections(stack_source, ['StackResource'])!
		return
	}
	// Distinct element types tie each missing-clone error to its own call.
	source := generic_stack_rejection_source + generic_borrowed_slice_rejection_source + '
fn main() {
	check_slice()
	check_stack()
}
'
	check_slice_rejections(source, ['Resource', 'StackResource'])!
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
