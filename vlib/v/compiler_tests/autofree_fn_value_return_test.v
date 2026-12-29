import arrays.parallel
import os

const autofree_fn_value_return_source = 'fn text(s string) string {
	return "v" + s
}

fn identity(s string) string {
	return s
}

fn call(f fn (string) string, s string) string {
	return f(s)
}

fn run(n int) int {
	s := "v".repeat(n)
	t := call(text, s)
	return t.len + s.len
}

fn run_identity(n int) int {
	s := "v".repeat(n)
	t := call(identity, s)
	return t.len + s.len
}

fn main() {
	eprintln("BEGIN fn_value")
	r := run(3)
	eprintln("END fn_value")
	eprintln("BEGIN identity")
	r2 := run_identity(2)
	eprintln("END identity")
	println(r + r2)
}
'

const autofree_fn_value_return_args = [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
	'-autofree', '-gc', 'none']

// The result of a call through an opaque fn-value parameter is owned by the
// caller: it is cloned from the call result and freed at scope exit, while
// the argument is freed exactly once (#37660). The identity case guards the
// clone against a double free of the argument.
fn test_autofree_frees_fn_value_call_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fn_value_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fn_value_return_source)!
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << ['-d', 'trace_free', '-d', 'trace_malloc', ...mode, '-o', output, 'run', source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec([...autofree_fn_value_return_args, ...args])
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region in ['fn_value', 'identity'] {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			mut allocs := 0
			for line in trace.split_into_lines() {
				if line.starts_with('_v_malloc ') || line.starts_with('malloc_noscan ')
					|| line.starts_with('_v_memdup_align ') || line.starts_with('malloc_uncollectable ') {
					allocs++
				}
			}
			frees := trace.count('free ptr:')
			// Both `t` and `s` are freed inside the region. The intermediate
			// call-result buffer may leak one allocation when the opaque
			// callee returns fresh storage, since freeing it would double-free
			// the argument when the callee returns it directly.
			assert allocs >= 2 && frees >= 2 && frees >= allocs - 1, '${mode} ${region}: allocs=${allocs} frees=${frees}\n${out.output}'
		}
	}
}
