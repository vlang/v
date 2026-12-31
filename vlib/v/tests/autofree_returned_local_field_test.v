import os

// With -autofree, a function that returns an array, a map or a struct field of a local
// struct gives the caller a copy and frees the whole local.
const autofree_returned_local_field_source = "module main

import os

struct Inner {
	list []string
	text string
}

struct View {
	name  string
	cols  []string
	attrs map[string]string
	inner Inner
}

fn new_view(n int) View {
	return View{
		name:  'v'.repeat(n)
		cols:  ['p'.repeat(n), 'q'.repeat(n)]
		attrs: {
			'k': 'w'.repeat(n)
		}
		inner: Inner{
			list: ['i'.repeat(n)]
			text: 't'.repeat(n)
		}
	}
}

fn cols(n int) []string {
	v := new_view(n)
	return v.cols
}

fn attrs(n int) map[string]string {
	v := new_view(n)
	return v.attrs
}

fn inner(n int) Inner {
	v := new_view(n)
	return v.inner
}

fn two_returns(n int) []string {
	v := new_view(n)
	if n > 100 {
		return []
	}
	return v.cols
}

fn two_slots(n int) ([]string, string) {
	v := new_view(n)
	return v.cols, v.name
}

fn updated(base View, n int) []string {
	v := View{
		...base
		name: 'u'.repeat(n)
	}
	return v.cols
}

fn main() {
	n := os.args.len + 5
	base := new_view(n)
	eprintln('BEGIN array')
	for _ in 0 .. 3 {
		r := cols(n)
		assert r == base.cols
	}
	eprintln('END array')
	eprintln('BEGIN map')
	for _ in 0 .. 3 {
		r := attrs(n)
		assert r.len == 1
	}
	eprintln('END map')
	eprintln('BEGIN struct')
	for _ in 0 .. 3 {
		r := inner(n)
		assert r.list == base.inner.list && r.text == base.inner.text
	}
	eprintln('END struct')
	eprintln('BEGIN returns')
	for _ in 0 .. 3 {
		r := two_returns(n)
		assert r == base.cols
	}
	eprintln('END returns')
	eprintln('BEGIN slots')
	for _ in 0 .. 3 {
		a, b := two_slots(n)
		assert a == base.cols && b == base.name
	}
	eprintln('END slots')
	for _ in 0 .. 3 {
		r := updated(base, n)
		assert r == base.cols
	}
	assert base.cols == ['p'.repeat(n), 'q'.repeat(n)]
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_local_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_local_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_local_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['array', 'map', 'struct', 'returns', 'slots'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
