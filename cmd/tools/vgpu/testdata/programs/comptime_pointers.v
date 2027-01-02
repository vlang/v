struct Point {
mut:
	x int
	y string
}

type Id = u32

struct Entry {
mut:
	next  &Entry = unsafe { nil }
	count i64
	data  voidptr
}

fn C.calloc(n u64, size u64) voidptr

struct Other {
mut:
	x int
}

fn (mut p Point) add(n int) {
	p.x += n
}

fn work(arg voidptr) voidptr {
	mut p := unsafe { &Point(arg) }
	p.add(5)
	return unsafe { nil }
}

fn main() {
	p := &Point{4, 'text'}
	raw := voidptr(p)
	mut q := unsafe { &Point(raw) }
	q.add(1)
	println(p.x)
	println(q.y)
	// Like the standard compiler, allow these casts outside unsafe too.
	o := &Other(raw)
	println(o.x)
	n := &Point(unsafe { nil })
	println(isnil(n))
	t := spawn work(raw)
	t.wait()
	println(p.x)
	println(sizeof(Entry) + sizeof(Id) + sizeof(&Entry) + sizeof(voidptr))
	mut entry := unsafe { &Entry(C.calloc(1, u64(sizeof(Entry)))) }
	println(isnil(entry.next))
	println(entry.count)
	println(unsafe { voidptr(i64(0)) == entry.data })
	yes := true
	println(int(yes) + 1)
	println(f64(yes))
}
