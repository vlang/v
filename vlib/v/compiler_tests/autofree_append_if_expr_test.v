import arrays.parallel
import os

const autofree_append_if_expr_source = 'fn append_if(c bool, a []string, b []string) int {
	mut d := []string{}
	d << if c { a } else { ["x"] }
	return d.len + a.len
}

fn main() {
	eprintln("BEGIN append_then")
	r := append_if(true, ["p"], ["q"])
	eprintln("END append_then")
	eprintln("BEGIN append_else")
	r2 := append_if(false, ["p"], ["q"])
	eprintln("END append_else")
	println(r + r2)
}
'

const autofree_append_if_expr_args = [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
	'-autofree', '-gc', 'none']

// Bulk-appending an `if` expression whose then branch clones a parameter
// and whose else branch allocates: the staging temporary owns its buffer on
// both paths, so it is freed after push_many transfers the elements (#37682).
fn test_autofree_frees_append_if_expr_source() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_if_expr_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_if_expr_source)!
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << ['-d', 'trace_free', '-d', 'trace_malloc', ...mode, '-o', output, 'run', source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec([...autofree_append_if_expr_args, ...args])
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, slack in {
			'append_then': 2
			'append_else': 3
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			mut allocs := 0
			for line in trace.split_into_lines() {
				if line.starts_with('_v_malloc ') || line.starts_with('malloc_noscan ')
					|| line.starts_with('_v_memdup_align ') || line.starts_with('malloc_uncollectable ') {
					allocs++
				}
			}
			frees := trace.count('free ptr:')
			// The append source buffer is freed after push_many; the slack
			// covers string element clones whose frees have no matching
			// counted allocation line in the trace.
			assert frees - allocs >= slack, '${mode} ${region}: allocs=${allocs} frees=${frees}\n${out.output}'
		}
	}
}
