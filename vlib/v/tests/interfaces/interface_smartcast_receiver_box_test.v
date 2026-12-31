// A method of the interface that a smartcast selects is dispatched on a header built for
// the call. The dispatcher passes only the object on, so the header lives in the caller's
// frame; a heap header was allocated by every call, and leaked under `-gc none`.
import os

interface Driver {
mut:
	tick() int
}

interface Querier {
mut:
	query(n int) int
}

struct Keeper {
mut:
	kept &Querier = unsafe { nil }
}

// keep has a body, so unlike a dispatched method it receives the header itself.
fn (mut q Querier) keep(mut k Keeper) {
	k.kept = q
}

struct Pg {
mut:
	n int
}

fn (mut p Pg) tick() int {
	return p.n
}

fn (mut p Pg) query(n int) int {
	p.n += n
	return p.n
}

fn query(mut d Driver, n int) int {
	if mut d is Querier {
		return d.query(n)
	}
	return -1
}

fn query_all(mut drivers []Driver, n int) int {
	mut sum := 0
	for mut d in drivers {
		if mut d is Querier {
			sum += d.query(n) + d.query(n)
		}
	}
	return sum
}

fn query_spawned(mut d Driver, n int) thread int {
	if mut d is Querier {
		return spawn d.query(n)
	}
	panic('not a Querier')
}

fn keep(mut d Driver, mut k Keeper) {
	if mut d is Querier {
		d.keep(mut k)
	}
}

@[noinline]
fn overwrite_stack(seed int) int {
	mut values := [256]int{}
	for i in 0 .. values.len {
		values[i] = seed + i
	}
	return values[7]
}

fn test_smartcast_receiver_reaches_the_object() {
	mut pg := &Pg{}
	mut d := Driver(pg)
	assert query(mut d, 2) == 2
	mut drivers := [d]
	assert query_all(mut drivers, 1) == 7
	assert pg.n == 4
	t := query_spawned(mut d, 3)
	assert overwrite_stack(1) == 8
	total := t.wait()
	assert total == 7
}

fn test_header_kept_by_a_method_with_a_body_outlives_the_call() {
	mut pg := &Pg{}
	mut d := Driver(pg)
	mut k := Keeper{}
	keep(mut d, mut k)
	assert overwrite_stack(3) == 10
	assert k.kept.query(5) == 5
	assert pg.n == 5
}

fn test_dispatched_smartcast_receiver_is_not_allocated() {
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	compiler := if shared_v3 != '' { shared_v3 } else { @VEXE }
	c_path := os.join_path(os.vtmp_dir(), 'iface_receiver_box_${os.getpid()}.c')
	defer { os.rm(c_path) or {} }
	compiled := os.exec([compiler, '-gc', 'none', '-o', c_path, @FILE])
	assert compiled.exit_code == 0, compiled.output
	generated := os.read_file(c_path)!
	for name in ['query', 'query_all'] {
		body := generated.all_after_last('\ni64 ${name}(').all_before('\n}')
		assert body.contains('Querier__query('), body
		assert !body.contains('memdup'), body
	}
	keep_body := generated.all_after_last('\nvoid keep(').all_before('\n}')
	assert keep_body.contains('memdup'), keep_body
}
