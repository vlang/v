import os

// A new value that a call puts in an option parameter is freed after the call.
const autofree_option_parameter_arg_source = "struct Inner {
	name string
	tags []string
}

struct Keep {
mut:
	s    string
	i    Inner
	list []string
	opt  ?Inner
	ref  &Inner = unsafe { nil }
}

fn guard_return(text ?string) string {
	if t := text {
		return t
	}
	return 'none'
}

fn (mut k Keep) guard_store(text ?string) {
	if t := text {
		k.s = t
	}
}

fn (mut k Keep) guard_push(text ?string) {
	if t := text {
		k.list << t
	} else {
		k.list << 'z'
	}
}

fn (mut k Keep) guard_struct(inner ?Inner) {
	if x := inner {
		k.i = x
		k.list << x.tags[0]
	}
}

fn (mut k Keep) guard_alias(inner ?Inner) {
	if x := inner {
		y := x
		k.i = y
	}
}

fn (mut k Keep) guard_ref(inner ?Inner) {
	if x := inner {
		k.ref = &x
	}
}

fn (mut k Keep) store_opt(inner ?Inner) {
	k.opt = inner
}

fn guard_slice(inner ?Inner) []string {
	if x := inner {
		return x.tags[..1]
	}
	return []
}

fn guard_value(text ?string) string {
	r := if t := text { t } else { 'none' }
	return r
}

fn or_struct(inner ?Inner) Inner {
	x := inner or { return Inner{} }
	return x
}

fn make(n int) Inner {
	return Inner{'n'.repeat(n + 3), ['t'.repeat(n + 3)]}
}

fn read_size(text ?string) int {
	t := text or { return 0 }
	return t.len
}

fn or_text(text ?string) string {
	return text or { 'none' }
}

fn churn(n int) int {
	a := ['#'.repeat(n + 3), '%'.repeat(n + 3), '&'.repeat(n + 3), '@'.repeat(n + 3)]
	return a.len
}

fn use_read(n int) {
	size := read_size('s'.repeat(n))
	assert churn(0) == 4 && size == 3
}

fn use_returned(n int) {
	text := guard_return('s'.repeat(n))
	assert churn(0) == 4 && text == 'sss'
}

fn use_unwrapped(n int) {
	text := or_text('s'.repeat(n))
	assert churn(0) == 4 && text == 'sss'
}

fn use_pushed(n int) {
	mut k := Keep{}
	k.guard_push('s'.repeat(n))
	assert churn(0) == 4 && k.list[0] == 'sss'
}

fn use_stored(n int) {
	mut k := Keep{}
	k.guard_struct(make(0))
	assert churn(0) == 4 && k.i.name == 'nnn' && k.i.tags[0] == 'ttt'
}

fn use_option(n int) {
	mut k := Keep{}
	k.store_opt(make(0))
	assert churn(0) == 4
	if x := k.opt {
		assert x.name == 'nnn' && x.tags[0] == 'ttt'
	}
}

fn use_literal(n int) {
	src := make(0)
	mut k := Keep{}
	k.store_opt(Inner{
		tags: src.tags
	})
	assert churn(0) == 4 && src.tags[0] == 'ttt'
	if x := k.opt {
		assert x.tags[0] == 'ttt'
	}
}

fn use_struct_result(n int) {
	x := or_struct(make(0))
	assert churn(0) == 4 && x.name == 'nnn' && x.tags[0] == 'ttt'
}

fn use_kept() {
	mut k := Keep{}
	k.guard_ref(make(0))
	k.list = guard_slice(make(0))
	assert churn(0) == 4 && k.ref.name == 'nnn' && k.ref.tags[0] == 'ttt'
	assert k.list[0] == 'ttt'
}

fn main() {
	eprintln('BEGIN read')
	use_read(3)
	eprintln('END read')
	eprintln('BEGIN returned')
	use_returned(3)
	eprintln('END returned')
	eprintln('BEGIN unwrapped')
	use_unwrapped(3)
	eprintln('END unwrapped')
	eprintln('BEGIN pushed')
	use_pushed(3)
	eprintln('END pushed')
	eprintln('BEGIN stored')
	use_stored(3)
	eprintln('END stored')
	eprintln('BEGIN option')
	use_option(3)
	eprintln('END option')
	eprintln('BEGIN literal')
	use_literal(3)
	eprintln('END literal')
	eprintln('BEGIN struct_result')
	use_struct_result(3)
	eprintln('END struct_result')
	use_kept()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_option_parameter_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_parameter_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_parameter_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['read', 'returned', 'unwrapped', 'pushed', 'stored', 'option', 'literal',
			'struct_result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
