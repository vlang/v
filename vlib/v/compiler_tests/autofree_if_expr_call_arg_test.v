import arrays.parallel
import os

const autofree_if_expr_call_arg_source = 'fn own(s string) string {
	return s.clone()
}

fn pick(a string, b string) string {
	return own(if a == "" { own(b) } else { a })
}

fn measure_then() int {
	r := pick("", "zz")
	return r.len
}

fn measure_else() int {
	r := pick("aa", "bb")
	return r.len
}

fn main() {
	eprintln("BEGIN then_branch")
	r := measure_then()
	eprintln("END then_branch")
	eprintln("BEGIN else_branch")
	r2 := measure_else()
	eprintln("END else_branch")
	println(r + r2)
}
'

const autofree_if_expr_call_args = [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
	'-autofree', '-gc', 'none']

// A call whose argument is an `if` expression with one fresh-call branch and
// one borrowed-ident branch: the staging temporary is owned on both paths
// (the borrowed branch is cloned), so it is freed after the call (#37655).
fn test_autofree_frees_if_expr_call_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_if_expr_call_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_if_expr_call_arg_source)!
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << ['-d', 'trace_free', '-d', 'trace_malloc', ...mode, '-o', output, 'run', source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec([...autofree_if_expr_call_args, ...args])
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region in ['then_branch', 'else_branch'] {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			mut allocs := 0
			for line in trace.split_into_lines() {
				if line.starts_with('_v_malloc ') || line.starts_with('malloc_noscan ')
					|| line.starts_with('_v_memdup_align ') || line.starts_with('malloc_uncollectable ') {
					allocs++
				}
			}
			frees := trace.count('free ptr:')
			assert allocs > 0 && allocs == frees, '${mode} ${region}: allocs=${allocs} frees=${frees}\n${out.output}'
		}
	}
}
