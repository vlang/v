import arrays.parallel
import os

const autofree_struct_field_replacement_source = r"import os

struct Child {
mut:
	s string
	a []string
	m map[string]string
}

fn make_child(n int) Child {
	return Child{
		s: 'x'.repeat(n)
		a: ['a'.repeat(n)]
		m: {
			'k': 'v'.repeat(n)
		}
	}
}

fn local_replace(n int) Child {
	mut c := make_child(n)
	eprintln('BEGIN local_s')
	c.s = 'y'.repeat(n)
	eprintln('END local_s')
	eprintln('BEGIN local_a')
	c.a = ['b'.repeat(n)]
	eprintln('END local_a')
	eprintln('BEGIN local_m')
	c.m = {
		'k': 'w'.repeat(n)
	}
	eprintln('END local_m')
	return c
}

fn mutate(mut c Child, n int) {
	eprintln('BEGIN param_s')
	c.s = 'p'.repeat(n)
	eprintln('END param_s')
	eprintln('BEGIN param_a')
	c.a = ['q'.repeat(n)]
	eprintln('END param_a')
	eprintln('BEGIN param_m')
	c.m = {
		'k': 'r'.repeat(n)
	}
	eprintln('END param_m')
}

fn param_replace(n int) {
	mut c := make_child(n)
	mutate(mut c, n)
	assert c.s.len == n && c.s[0] == `p`
	assert c.a.len == 1 && c.a[0].len == n && c.a[0][0] == `q`
	assert c.m['k'].len == n && c.m['k'][0] == `r`
}

fn repeated_replace(n int) {
	mut c := make_child(n)
	eprintln('BEGIN repeat')
	for i in 0 .. 3 {
		m := n + i
		c.s = 's'.repeat(m)
		c.a = ['a'.repeat(m)]
		c.m = {
			'k': 'm'.repeat(m)
		}
	}
	eprintln('END repeat')
	assert c.s.len == n + 2
	assert c.a[0].len == n + 2
	assert c.m['k'].len == n + 2
}

fn main() {
	n := os.args.len + 5
	c := local_replace(n)
	assert c.s.len == n && c.s[0] == `y`
	assert c.a.len == 1 && c.a[0].len == n && c.a[0][0] == `b`
	assert c.m['k'].len == n && c.m['k'][0] == `w`
	param_replace(n)
	repeated_replace(n)
	println('ok')
}
"

// Replacing an owned string, array or map struct field must release the previous
// field value under -autofree, both locally and through a mutable parameter (#34678).
fn test_autofree_struct_field_replacement_frees_previous_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_field_replacement_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_field_replacement_source)!
	mut commands := [][]string{}
	for flags in [['-autofree'], ['-ownership', '-autofree']] {
		for mode in [['-no-parallel'], []string{}] {
			output := os.join_path(root, 'program_${commands.len}')
			commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', '-d', 'trace_free', ...flags, ...mode, '-o', output, 'run', source]
		}
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, out in results {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
		assert out.output.contains('\nok\n'), '${commands[i]}: ${out.output}'
		for region, expected in {
			'local_s': 1
			'local_a': 2
			'local_m': 6
			'param_s': 1
			'param_a': 2
			'param_m': 6
			'repeat':  27
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${commands[i]} ${region}: ${out.output}'
		}
	}
}
