// vtest vflags: -autofree -gc none
// A closure that captures a local by value gets its own copy: releasing the
// closure must not free a value the local (or the caller) still owns.
import builtin.closure

struct Item {
	name string
	tags []string
}

fn text(s string) string {
	return s.repeat(2)
}

fn test_lifetime_reclaim_keeps_captured_locals() {
	mut lifetime := closure.new_lifetime()
	names := [text('a'), text('b')]
	s := text('x')
	item := Item{text('i'), [text('t')]}
	m := {
		'k': text('v')
	}
	mut count := [text('c')]
	lifetime.frame(fn [names, s, item, m, mut count] () {
		count << text('d')
		assert names.len == 2
		assert s == 'xx'
		assert item.tags == ['tt']
		assert m['k'] == 'vv'
		assert count == ['cc', 'dd']
	})!
	lifetime.reclaim_all()!
	assert names == ['aa', 'bb']
	assert s == 'xx'
	assert item.name == 'ii'
	assert item.tags == ['tt']
	assert m['k'] == 'vv'
	assert count == ['cc']
}

fn join_borrowed(names []string, sep string) string {
	f := fn [names, sep] () string {
		return names.join(sep)
	}
	return f()
}

fn test_capture_of_borrowed_params() {
	names := [text('a'), text('b')]
	assert join_borrowed(names, ',') == 'aa,bb'
	assert join_borrowed(names, ';') == 'aa;bb'
	assert names == ['aa', 'bb']
}

fn make_prefixer(prefix string) fn (string) string {
	return fn [prefix] (x string) string {
		return prefix + x
	}
}

fn test_returned_closure_and_lambda() {
	p := text('p')
	g := make_prefixer(p)
	assert g('1') == 'pp1'
	assert g('2') == 'pp2'
	assert p == 'pp'
	suffix := text('s')
	out := [1, 2].map(|n| '${n}${suffix}')
	assert out == ['1ss', '2ss']
	assert suffix == 'ss'
}

// A type with its own free() that holds a handle and has no clone() keeps moving
// into the closure, so it's freed once.
struct Res {
	id    int
	frees &int = unsafe { nil }
}

fn (r &Res) free() {
	if r.frees != unsafe { nil } {
		unsafe {
			(*r.frees)++
		}
	}
}

struct ResHolder {
	name string
	res  Res
}

struct ClonedRes {
	id    int
	frees &int = unsafe { nil }
}

fn (r &ClonedRes) free() {
	if r.frees != unsafe { nil } {
		unsafe {
			(*r.frees)++
		}
	}
}

fn (r &ClonedRes) clone() ClonedRes {
	return ClonedRes{
		id:    r.id
		frees: r.frees
	}
}

fn capture_res(frees &int) {
	r := Res{
		id:    7
		frees: frees
	}
	f := fn [r] () int {
		return r.id
	}
	assert f() == 7
}

fn capture_res_holder(frees &int) {
	h := ResHolder{
		name: text('h')
		res:  Res{
			id:    8
			frees: frees
		}
	}
	f := fn [h] () string {
		return h.name
	}
	assert f() == 'hh'
}

fn capture_cloned_res(frees &int) {
	r := ClonedRes{
		id:    9
		frees: frees
	}
	f := fn [r] () int {
		return r.id
	}
	assert f() == 9
	assert r.id == 9
}

fn test_captured_handle_without_clone_is_freed_once() {
	mut frees := 0
	capture_res(&frees)
	assert frees == 1
	frees = 0
	capture_res_holder(&frees)
	assert frees == 1
}

// A sum that owns a pointer to a handle with no clone() keeps moving into the closure too:
// copying the sum would give the closure its own box of the same handle.
type ResChoice = &Res | int

fn capture_res_choice(frees &int) {
	r := ResChoice(&Res{
		id:    10
		frees: frees
	})
	f := fn [r] () int {
		if r is &Res {
			return r.id
		}
		return 0
	}
	assert f() == 10
}

fn test_captured_sum_pointer_to_handle_without_clone_is_freed_once() {
	mut frees := 0
	capture_res_choice(&frees)
	assert frees == 1
}

fn test_captured_handle_with_clone_is_copied() {
	mut frees := 0
	capture_cloned_res(&frees)
	assert frees == 2
}

struct Call {
	name string
}

struct Lit {
	v int
}

type Expr = &Call | Lit

struct Cmp {
	left Expr
	op   int
}

fn (e Cmp) compile() fn () int {
	return fn [e] () int {
		return e.op
	}
}

fn new_cmp(name string) Cmp {
	return Cmp{
		left: &Call{
			name: text(name)
		}
		op:   2
	}
}

fn returned_capture(name string) fn () string {
	c := new_cmp(name)
	return fn [c] () string {
		if c.left is &Call {
			return c.left.name
		}
		return ''
	}
}

fn call_name(e Expr) string {
	if e is &Call {
		return e.name
	}
	return ''
}

// A sum that owns its pointer variant frees what it points to, so a captured copy gets
// its own copy of that value too.
fn test_capture_of_a_sum_with_a_pointer_variant() {
	mut lifetime := closure.new_lifetime()
	ast := new_cmp('abs')
	for _ in 0 .. 3 {
		lifetime.frame(fn [ast] () {
			f := ast.compile()
			assert f() == 2
		})!
		lifetime.reclaim_all()!
	}
	assert call_name(ast.left) == 'absabs'
	for _ in 0 .. 3 {
		lifetime.frame(fn () {
			f := returned_capture('mod')
			assert f() == 'modmod'
		})!
		lifetime.reclaim_all()!
	}
	lifetime.dispose()!
}

struct ManualCapture {
	clones &int
}

fn (v &ManualCapture) clone() ManualCapture {
	// The test keeps this counter alive until the closure is reclaimed.
	unsafe { (*v.clones)++ }
	return ManualCapture{v.clones}
}

fn (v &ManualCapture) free() {}

// A manual cleanup body transfers the original handle into the closure.
@[manualfree]
fn manual_capture(clones &int) fn () int {
	handle := ManualCapture{clones}
	return fn [handle] () int {
		return *handle.clones
	}
}

fn test_manualfree_capture_keeps_the_explicit_transfer() {
	mut clones := 0
	f := manual_capture(&clones)
	assert f() == 0
}

// The state of a lifetime can get memory that was released with data in it. That data is
// not an older state, so nothing in it may be freed.
fn test_new_lifetime_ignores_the_old_content_of_its_memory() {
	mut lifetimes := []closure.Lifetime{}
	for _ in 0 .. 4 {
		mut blocks := []voidptr{}
		for i in 0 .. 400 {
			size := 48 + (i % 20) * 16
			block := unsafe { malloc(size) }
			// Different words: an array whose `data` and `offset` are equal frees nothing.
			for j in 0 .. size / 8 {
				unsafe {
					(&u64(block))[j] = u64(j + 1) << 32
				}
			}
			blocks << block
		}
		for block in blocks {
			unsafe { free(block) }
		}
		lifetimes << closure.new_lifetime()
	}
	assert lifetimes.len == 4
	for mut lifetime in lifetimes {
		lifetime.dispose()!
	}
}
