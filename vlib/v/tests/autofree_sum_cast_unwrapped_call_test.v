import os

// A local owns a call result that is unwrapped and cast to a sum type.
const autofree_sum_cast_unwrapped_call_source = "struct Name {
	name string
}

struct Other {
	list []string
}

type Expr = Name | Other | int

struct Keep {
	name Name
}

fn new_name(i int) !Name {
	if i == 2 {
		return error('two')
	}
	return Name{'n' + i.str()}
}

fn opt_name(i int) ?Name {
	if i == 2 {
		return none
	}
	return Name{'o' + i.str()}
}

fn (k &Keep) kept(i int) !Name {
	if i == 2 {
		return error('two')
	}
	return k.name
}

fn suffixes(e Expr) !Expr {
	mut result := e
	return result
}

fn size(e Expr) int {
	return match e {
		Name { e.name.len }
		Other { e.list.len }
		int { 0 }
	}
}

fn bang(i int) !Expr {
	e := Expr(new_name(i)!)
	result := suffixes(e)!
	return result
}

fn quest(i int) ?Expr {
	e := Expr(opt_name(i)?)
	result := suffixes(e) or { return none }
	return result
}

fn ret(i int) int {
	e := Expr(new_name(i) or { return -1 })
	return size(e)
}

fn lit(i int) int {
	e := Expr(new_name(i) or { Name{'z'.repeat(5)} })
	return size(e)
}

fn keep(i int, k &Keep) int {
	e := Expr(k.kept(i) or { return -1 })
	return size(e)
}

fn loop(i int) int {
	mut n := 0
	for j in 0 .. i + 2 {
		e := Expr(opt_name(j) or { continue })
		n += size(e)
	}
	return n
}

fn moved(i int) []Expr {
	mut out := []Expr{}
	e := Expr(new_name(i) or { return out })
	out << e
	return out
}

fn use_propagated(k &Keep) {
	for i in 0 .. 2 {
		e := bang(i) or { return }
		assert size(e) == 2 && k.name.name.len == 8
	}
}

fn use_option(k &Keep) {
	for i in 0 .. 3 {
		e := quest(i) or { return }
		assert size(e) == 2 && k.name.name.len == 8
	}
}

fn use_returned(k &Keep) {
	mut sum := k.name.name.len
	for i in 0 .. 2 {
		sum += ret(i)
	}
	assert sum == 12
}

fn use_fallback(k &Keep) {
	first := lit(0)
	assert first == 2 && k.name.name.len == 8
}

fn use_kept(k &Keep) {
	first := keep(0, k)
	second := keep(1, k)
	assert first == 8 && second == 8
}

fn use_loop(k &Keep) {
	total := loop(2)
	assert total == 6 && k.name.name.len == 8
}

fn main() {
	k := Keep{Name{'keep'.repeat(2)}}
	eprintln('BEGIN propagated')
	use_propagated(&k)
	eprintln('END propagated')
	eprintln('BEGIN option')
	use_option(&k)
	eprintln('END option')
	eprintln('BEGIN returned')
	use_returned(&k)
	eprintln('END returned')
	eprintln('BEGIN fallback')
	use_fallback(&k)
	eprintln('END fallback')
	eprintln('BEGIN kept')
	use_kept(&k)
	eprintln('END kept')
	eprintln('BEGIN loop')
	use_loop(&k)
	eprintln('END loop')
	list := moved(1)
	first := ret(2)
	second := lit(2)
	assert first == -1 && second == 5 && list.len == 1 && size(list[0]) == 2
	assert k.name.name == 'keepkeep'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_sum_cast_unwrapped_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_unwrapped_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_unwrapped_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['propagated', 'option', 'returned', 'fallback', 'kept', 'loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
