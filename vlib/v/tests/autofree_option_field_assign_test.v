import os

// An assignment to an option field frees the old value. An if guard that replaces the field
// keeps its own copy of the old value, so freeing the field is safe.
const autofree_option_field_assign_source = "struct Profile {
	title string
	tags  []string
}

struct Account {
mut:
	nickname ?string
	hobbies  ?[]string
	profile  ?Profile
}

struct Guarded {
mut:
	name ?string
}

fn profile(n int) Profile {
	return Profile{
		title: 'title \${n}'
		tags:  ['tag \${n}']
	}
}

fn (mut g Guarded) take() ?string {
	if name := g.name {
		g.name = none
		return name
	}
	return none
}

fn (mut g Guarded) next(n int) ?string {
	if name := g.name {
		g.name = 'next \${n}'
		return name
	}
	return none
}

fn run_assign(n int) {
	mut a := Account{}
	for i in 0 .. n {
		eprintln('BEGIN assign')
		a.nickname = 'name \${i}'
		a.hobbies = ['hobby \${i}', 'other \${i}']
		a.profile = profile(i)
		a.nickname = none
		a.hobbies = none
		a.profile = none
		eprintln('END assign')
	}
}

fn run_guard(n int) {
	mut g := Guarded{}
	eprintln('BEGIN guard')
	{
		g.name = 'old'.repeat(n)
		got := g.take() or { '' }
		assert got == 'old'.repeat(n)
		g.name = none
	}
	eprintln('END guard')
	mut g2 := Guarded{}
	eprintln('BEGIN replace')
	{
		g2.name = 'old'.repeat(n)
		kept := g2.next(2) or { '' }
		assert kept == 'old'.repeat(n)
		assert g2.name == ?string('next 2')
		g2.name = none
	}
	eprintln('END replace')
}

fn main() {
	run_assign(2)
	run_guard(3)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_option_field_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_field_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_field_assign_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
	for name in ['assign', 'guard', 'replace'] {
		r := region(out.output, name)
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		assert allocs > 0, '${name}: ${out.output}'
		assert r.count('free ptr:') == allocs, '${name}: ${r.count('free ptr:')} of ${allocs}: ${out.output}'
	}
}
