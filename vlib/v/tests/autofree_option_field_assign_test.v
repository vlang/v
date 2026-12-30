import os

// An assignment to an option field frees the old value, and a guard keeps its own copy.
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

struct Holder {
mut:
	kept ?string
}

fn profile(n int) Profile {
	return Profile{
		title: 'title \${n}'
		tags:  ['tag \${n}']
	}
}

// This reuses storage that was freed by mistake.
fn reuse() {
	other := ['x'.repeat(7), 'y'.repeat(7), 'z'.repeat(5)]
	assert other.len == 3
}

fn (mut a Account) clear() {
	a.nickname = none
	a.profile = none
	reuse()
}

fn (mut a Account) take_nickname() string {
	if name := a.nickname {
		a.nickname = none
		reuse()
		return name
	}
	return ''
}

fn (mut a Account) take_profile() string {
	if p := a.profile {
		a.clear()
		return p.title + p.tags[0]
	}
	return ''
}

fn (mut a Account) next_profile(n int) string {
	if p := a.profile {
		a.profile = profile(n)
		reuse()
		return p.title
	}
	return ''
}

fn (mut h Holder) use(text string) string {
	h.kept = none
	reuse()
	return text + '!'
}

// The value of `or` is a copy, so a later assignment does not change it.
fn (mut a Account) swap() string {
	old := a.nickname or { 'none' }
	hobby := a.first_hobby()
	a.nickname = hobby
	a.hobbies = none
	reuse()
	length := size(a.nickname or { '' })
	return '\${old} \${length} ' + (a.nickname or { '' })
}

fn (a &Account) first_hobby() ?string {
	hobbies := a.hobbies or { return none }
	return hobbies[0]
}

fn size(s string) int {
	return s.len
}

fn check(n int) {
	mut a := Account{}
	a.nickname = 'name \${n}'
	assert a.take_nickname() == 'name \${n}'
	assert a.take_nickname() == ''
	a.nickname = 'old \${n}'
	a.hobbies = ['new \${n}']
	assert a.swap() == 'old \${n} 5 new \${n}'
	a.profile = profile(n)
	assert a.next_profile(n + 1) == 'title \${n}'
	assert a.take_profile() == 'title \${n + 1}tag \${n + 1}'
	assert a.profile == none
	mut h := Holder{}
	h.kept = 'kept \${n}'
	assert h.use(h.kept or { '' }) == 'kept \${n}!'
}

fn run(n int) {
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

fn main() {
	run(1)
	for n in 0 .. 3 {
		check(n)
	}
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
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['assign'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
