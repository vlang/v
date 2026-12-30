import os

// The value of `f() or { ... }` in these calls has no name, so the caller frees it after the call.
const autofree_or_value_argument_source = "struct Config {
	name  string
	words []string
}

struct Keeper {
mut:
	names []string
	lists [][]string
}

fn (mut k Keeper) keep(name string) int {
	k.names << name
	return name.len
}

fn (mut k Keeper) keep_list(list []string) int {
	k.lists << list
	return list.len
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn word(i int) ?string {
	if i % 2 == 1 {
		return none
	}
	return 'word\${i}'
}

fn words(i int) ![]string {
	if i % 2 == 1 {
		return error('no words')
	}
	return ['a\${i}', 'b\${i}']
}

fn size(s string) int {
	return s.len
}

fn total(list []string) int {
	mut n := 0
	for s in list {
		n += s.len
	}
	return n
}

fn checked(list []string) !int {
	if list.len == 0 {
		return error('empty')
	}
	return total(list)
}

fn list(i int) ![]string {
	if i == 9 {
		return error('no list')
	}
	return ['c\${i}', 'd']
}

fn same(s string) string {
	return s
}

fn nested(i int) ?int {
	return checked(words(i) or { return none }) or { return none }
}

fn new_values(i int) !int {
	mut n := size(word(i) or { 'none' })
	n += size(word(i) or { 'none\${i}' })
	n += total(words(i) or { []string{} })
	n += total(words(i) or { ['c\${i}', 'd\${i}'] })
	n += total(list(i)!)
	n += total(words(i) or { return n })
	return n
}

fn loops(count int) int {
	mut n := 0
	for i in 0 .. count {
		n += size(word(i) or { continue })
	}
	for i in 0 .. count {
		n += total(words(i) or { break })
	}
	return n
}

// The fallback belongs to the caller, or the callee keeps or returns the value.
fn borrowed(c &Config, i int) int {
	return size(word(i) or { c.name }) + total(words(i) or { c.words })
}

fn kept(mut k Keeper, i int) int {
	return k.keep(word(i) or { 'kept\${i}' }) + k.keep_list(words(i) or { ['kept\${i}'] })
}

fn run() int {
	mut n := 0
	for i in 0 .. 4 {
		n += nested(i) or { 1 }
		n += (new_values(i) or { 0 }) + loops(i)
		s := same(word(i) or { 'same\${i}' })
		n += s.len
	}
	return n
}

fn main() {
	eprintln('BEGIN')
	mut n := 0
	for _ in 0 .. 3 {
		n += run()
	}
	eprintln('END')
	config := &Config{
		name:  text(`n`, 5)
		words: [text(`w`, 2), text(`v`, 3)]
	}
	for i in 0 .. 4 {
		assert borrowed(config, i) == if i % 2 == 1 { 10 } else { 9 }
	}
	assert config.name == 'nnnnn' && config.words == ['ww', 'vvv']
	mut keeper := Keeper{}
	assert kept(mut keeper, 0) == 7 && kept(mut keeper, 1) == 6
	assert keeper.names == ['word0', 'kept1']
	assert keeper.lists == [['a0', 'b0'], ['kept1']]
	println('ok \${n}')
}
"

fn test_autofree_frees_or_value_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_or_value_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_or_value_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
