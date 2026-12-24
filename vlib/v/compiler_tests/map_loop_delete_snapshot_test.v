import os

// A `for k, v in m` loop whose body deletes from `m` iterates a cloned snapshot.
// Every exit that jumps past the code after the loop must release it, or the
// snapshot leaks once per call. The program counts live heap blocks, so a leaked
// snapshot makes it fail its assertion.
const map_loop_delete_snapshot_source = r"struct Cache {
mut:
	m map[int]int
}

fn (mut c Cache) evict(limit int) bool {
	for k, v in c.m {
		if v >= limit {
			c.m.delete(k)
			return true
		}
	}
	return false
}

fn (mut c Cache) evict_break_outer(limit int) int {
	mut n := 0
	outer: for k, v in c.m {
		if v >= limit {
			for _ in 0 .. 1 {
				c.m.delete(k)
				n++
				break outer
			}
		}
	}
	return n
}

fn (mut c Cache) evict_continue_outer(limit int) int {
	mut n := 0
	outer: for k, v in c.m {
		if v >= limit {
			c.m.delete(k)
			n++
			continue outer
		}
	}
	return n
}

fn C.v_prealloc_test_heap_counts(allocs &int, frees &int) int

fn live() int {
	mut a := 0
	mut f := 0
	C.v_prealloc_test_heap_counts(&a, &f)
	return a - f
}

fn main() {
	before := live()
	for _ in 0 .. 10 {
		mut c := Cache{}
		for i in 0 .. 50 {
			c.m[i] = i
		}
		assert c.evict(25)
		unsafe { c.m.free() }
	}
	assert live() == before, 'return leaks the snapshot'
	for _ in 0 .. 10 {
		mut c := Cache{}
		for i in 0 .. 50 {
			c.m[i] = i
		}
		assert c.evict_break_outer(25) == 1
		unsafe { c.m.free() }
	}
	assert live() == before, 'break outer leaks the snapshot'
	for _ in 0 .. 10 {
		mut c := Cache{}
		for i := 0; i < 50; i++ {
			c.m[i] = 25
		}
		assert c.evict_continue_outer(25) == 50
		unsafe { c.m.free() }
	}
	assert live() == before, 'continue outer leaks the snapshot'
}
"

fn test_map_delete_loop_releases_snapshot_on_early_exits() {
	root := os.join_path(os.vtmp_dir(), 'map_loop_delete_snapshot_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, map_loop_delete_snapshot_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc', 'none',
		'-d', 'track_heap', '-d', 'track_heap_test_stub', '-o', os.join_path(root, 'program'),
		'run', source])
	assert out.exit_code == 0, out.output
}

// A reference loop value whose key the body already deleted refers to the snapshot.
// The return expression and the defers must read it before the snapshot is released.
// `read` allocates and fills blocks of the sizes that the snapshot can have, so that
// a snapshot released too early no longer holds the old value.
const map_loop_delete_snapshot_reference_source = r"struct Item {
	name string
	n    int
	pad  [4]int
}

struct Outcome {
mut:
	seen []int
}

fn items() map[string]Item {
	return {
		'a': Item{name: 'aa', n: 1}
		'b': Item{name: 'bb', n: 2}
	}
}

fn read(item &Item) int {
	for capacity in 1 .. 33 {
		for _ in 0 .. 8 {
			unsafe {
				size := capacity * int(sizeof(Item))
				block := malloc(size)
				vmemset(block, 0x7f, size)
			}
		}
	}
	return item.n
}

fn fail(n int) !int {
	return error('failed ${n}')
}

fn return_value(mut m map[string]Item) int {
	for k, mut v in m {
		m.delete('b')
		if k == 'b' {
			return read(v)
		}
	}
	return 0
}

fn return_struct(mut m map[string]Item) Item {
	for k, mut v in m {
		m.delete('b')
		if k == 'b' {
			return *v
		}
	}
	return Item{}
}

fn return_error(mut m map[string]Item) !int {
	for k, mut v in m {
		m.delete('b')
		if k == 'b' {
			return error('n ${read(v)}')
		}
	}
	return 0
}

fn return_from_reference(m &map[string]Item) int {
	for k, v in m {
		unsafe { m.delete('b') }
		if k == 'b' {
			return read(v)
		}
	}
	return 0
}

fn return_with_defer(mut m map[string]Item, mut outcome Outcome) int {
	for k, mut v in m {
		defer { outcome.seen << read(v) }
		m.delete('b')
		if k == 'b' {
			return 5
		}
	}
	return 0
}

fn propagate_with_defer(mut m map[string]Item, mut outcome Outcome) !int {
	for k, mut v in m {
		defer { outcome.seen << read(v) }
		m.delete('b')
		if k == 'b' {
			return fail(v.n)! + 1
		}
	}
	return 0
}

fn break_outer_with_defer(mut m map[string]Item, mut outcome Outcome) {
	outer: for k, mut v in m {
		defer { outcome.seen << read(v) }
		m.delete('b')
		if k == 'b' {
			break outer
		}
	}
}

fn continue_outer_with_defer(mut m map[string]Item, mut outcome Outcome) {
	outer: for _ in 0 .. 1 {
		for k, mut v in m {
			defer { outcome.seen << read(v) }
			m.delete('b')
			if k == 'b' {
				continue outer
			}
		}
	}
}

fn main() {
	mut m := items()
	assert return_value(mut m) == 2
	m = items()
	item := return_struct(mut m)
	assert item.name == 'bb' && item.n == 2
	m = items()
	mut message := ''
	return_error(mut m) or { message = err.msg() }
	assert message == 'n 2'
	m = items()
	assert return_from_reference(&m) == 2

	m = items()
	mut outcome := Outcome{}
	assert return_with_defer(mut m, mut outcome) == 5
	assert outcome.seen == [1, 2], 'return'
	m = items()
	outcome = Outcome{}
	propagate_with_defer(mut m, mut outcome) or { message = err.msg() }
	assert message == 'failed 2'
	assert outcome.seen == [1, 2], 'propagation'
	m = items()
	outcome = Outcome{}
	break_outer_with_defer(mut m, mut outcome)
	assert outcome.seen == [1, 2], 'break outer'
	m = items()
	outcome = Outcome{}
	continue_outer_with_defer(mut m, mut outcome)
	assert outcome.seen == [1, 2], 'continue outer'
}
"

fn test_map_delete_loop_keeps_snapshot_for_return_values_and_defers() {
	root := os.join_path(os.vtmp_dir(), 'map_loop_delete_snapshot_reference_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, map_loop_delete_snapshot_reference_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc', 'none',
		'-o', os.join_path(root, 'program'), 'run', source])
	assert out.exit_code == 0, out.output
}
