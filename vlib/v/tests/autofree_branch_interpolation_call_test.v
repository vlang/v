import os

// With -autofree, `s := if c { v.text() } else { '' }` frees the new string that a branch gets
// from a function whose returns are all string interpolations.
const autofree_branch_interpolation_call_source = "import os
struct Cl { name string }
fn (e Cl) str() string { return ' RET \${e.name}' }
fn (e Cl) tx() string { return ' RET \${e.name}' }
fn (e Cl) ad() string { return ' RET ' + e.name }
fn fr(e Cl) string { return ' RET \${e.name}' }
struct Ho { r ?Cl c Cl }
fn (h Ho) guard_str() int { r := if x := h.r { x.str() } else { '' } return r.len }
fn (h Ho) guard_method() int { r := if x := h.r { x.tx() } else { '' } return r.len }
fn (h Ho) guard_plus() int { r := if x := h.r { x.ad() } else { '' } return r.len }
fn (h Ho) guard_fn() int { r := if x := h.r { fr(x) } else { '' } return r.len }
fn (h Ho) field_str() int { r := if h.c.name.len > 1 { h.c.str() } else { '' } return r.len }
fn (h Ho) field_method() int { r := if h.c.name.len > 1 { h.c.tx() } else { '' } return r.len }
fn (h Ho) local_method() int { c := h.c r := if h.c.name.len > 1 { c.tx() } else { '' } return r.len }
fn (h Ho) field_fn() int { r := if h.c.name.len > 1 { fr(h.c) } else { '' } return r.len }
fn main() {
	n := os.args.len + 5
	h := Ho{r: Cl{'k'.repeat(n)}, c: Cl{'k'.repeat(n)}}
	mut t := 0
	eprintln('BEGIN guard_str')
	for _ in 0 .. 3 { t += h.guard_str() }
	eprintln('END guard_str')
	eprintln('BEGIN guard_method')
	for _ in 0 .. 3 { t += h.guard_method() }
	eprintln('END guard_method')
	eprintln('BEGIN guard_plus')
	for _ in 0 .. 3 { t += h.guard_plus() }
	eprintln('END guard_plus')
	eprintln('BEGIN guard_fn')
	for _ in 0 .. 3 { t += h.guard_fn() }
	eprintln('END guard_fn')
	eprintln('BEGIN field_str')
	for _ in 0 .. 3 { t += h.field_str() }
	eprintln('END field_str')
	eprintln('BEGIN field_method')
	for _ in 0 .. 3 { t += h.field_method() }
	eprintln('END field_method')
	eprintln('BEGIN local_method')
	for _ in 0 .. 3 { t += h.local_method() }
	eprintln('END local_method')
	eprintln('BEGIN field_fn')
	for _ in 0 .. 3 { t += h.field_fn() }
	eprintln('END field_fn')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_branch_interpolation_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_branch_interpolation_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_branch_interpolation_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['guard_str', 'guard_method', 'guard_plus', 'guard_fn', 'field_str', 'field_method',
			'local_method', 'field_fn'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
