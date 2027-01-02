import os

// A generic function copies an array, map or struct parameter that it stores in another value.
const autofree_generic_container_param_source = "struct Cat {
	name string
}

struct Box {
	cats []Cat
	cat  Cat
	name string
}

struct Group {
	by_name map[string]Cat
}

struct Stack[T] {
mut:
	all  [][]T
	last []T
}

fn (mut s Stack[T]) push(items []T) {
	s.all << items
	s.last = items
}

fn boxed[T](cats []Cat, cat Cat, x T) Box {
	return Box{
		cats: cats
		cat:  cat
		name: x.str()
	}
}

fn local_box[T](cats []Cat, x T) ?Box {
	mut box := Box{}
	box = Box{
		cats: cats
		name: x.str()
	}
	return box
}

fn grouped[T](by_name map[string]Cat, x T) Group {
	assert x == x
	return Group{by_name}
}

fn twice[T](x T) []T {
	return if true { [x, x] } else { []T{} }
}

fn nested[T](x T) [][]T {
	return [twice(x)]
}

fn captured[T](cats []Cat, x T) Box {
	make := fn [cats] () Box {
		return Box{
			cats: cats
		}
	}
	assert x == x
	return make()
}

fn same[T](x T) T {
	return x
}

fn count[T](cats []Cat, x T) int {
	box := Box{
		cats: cats
		name: x.str()
	}
	return box.cats.len
}

fn cats(n int) []Cat {
	return [Cat{'c'.repeat(n)}]
}

// This reuses storage that was freed by mistake.
fn reuse() {
	other := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(3)]
	assert other.len == 3
}

fn use_box(n int) {
	list := cats(n)
	cat := Cat{'d'.repeat(n)}
	box := boxed(list, cat, 7)
	assert box.cats[0].name.len + box.cat.name.len + list[0].name.len + cat.name.len == 4 * n
}

fn use_new_box(n int) {
	box := boxed(cats(n), Cat{'d'.repeat(n)}, 7)
	assert box.cats[0].name.len == n && box.cat.name.len == n
}

fn use_twice(n int) {
	list := cats(n)
	both := twice(list)
	assert both[0][0].name.len + both[1][0].name.len + list[0].name.len == 3 * n
}

fn use_stack(n int) {
	list := cats(n)
	mut s := Stack[Cat]{}
	s.push(list)
	assert s.all[0][0].name.len + s.last[0].name.len + list[0].name.len == 3 * n
}

fn copy_of(list []Cat) []Cat {
	box := captured(list, 1)
	reuse()
	return box.cats
}

fn check(n int) {
	list := cats(n)
	expected := 'c'.repeat(n)
	assert copy_of(list)[0].name == expected
	reuse()
	assert list[0].name == expected
	box := local_box(list, 1) or { panic('none') }
	deep := nested(list)
	words := ['w'.repeat(n)]
	pair := twice(words)
	by_name := {
		'k': Cat{expected}
	}
	group := grouped(by_name, 1)
	again := same(list)
	assert count(list, 1) == 1
	reuse()
	assert box.cats[0].name == expected && deep[0][1][0].name == expected
	assert pair[0][0] == words[0] && pair[1][0] == words[0]
	assert group.by_name['k'].name == expected && by_name['k'].name == expected
	assert again[0].name == expected && list[0].name == expected
}

fn main() {
	eprintln('BEGIN box')
	use_box(3)
	eprintln('END box')
	eprintln('BEGIN new')
	use_new_box(3)
	eprintln('END new')
	eprintln('BEGIN twice')
	use_twice(3)
	eprintln('END twice')
	eprintln('BEGIN stack')
	use_stack(3)
	eprintln('END stack')
	for n in 3 .. 6 {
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

fn test_autofree_generic_container_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_container_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_container_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['box', 'new', 'twice', 'stack'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
