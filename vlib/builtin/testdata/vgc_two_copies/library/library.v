module library

// lib_work allocates, collects with the library's vgc, and returns how many strings survived.
@[export: 'lib_work']
pub fn lib_work() int {
	mut a := []string{}
	for i in 0 .. 1000 {
		a << i.str() + 'x'
	}
	gc_collect()
	mut n := 0
	for i, s in a {
		if s == '${i}x' {
			n++
		}
	}
	return n
}
