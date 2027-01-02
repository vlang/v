struct Cache {
mut:
	n    int
	ptrs [16]voidptr
	nums [3]u16
	f    f32
	list []int
}

struct P {
mut:
	cache Cache
	all   [4]Cache
}

fn clear(mut p P) {
	unsafe { vmemset(&p.cache.ptrs[0], 0, int(sizeof(p.cache.ptrs))) }
}

fn main() {
	mut p := P{}
	p.cache.ptrs[3] = voidptr(&p)
	p.cache.ptrs[15] = voidptr(&p)
	p.cache.nums[0] = 7
	println(sizeof(p.cache.ptrs))
	println(sizeof(p.cache.nums))
	println(sizeof(p.cache.n))
	println(sizeof(p.cache.f))
	println(sizeof(p.cache.nums[1]))
	clear(mut p)
	println(p.cache.ptrs[3] == unsafe { nil })
	println(p.cache.ptrs[15] == unsafe { nil })
	println(p.cache.nums[0])
	unsafe { prealloc_discard_pages(&p, 8) }
}
