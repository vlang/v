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
