fn C.strlen(s &char) uint
fn C.memset(p voidptr, c i32, n uint) voidptr

fn store(mut words []u32, index int, value u32) {
	data := unsafe { voidptr(&u32(words.data) + index) }
	unsafe {
		*&u32(data) = value
	}
}

fn text() string {
	mut buf := [32]char{}
	C.memset(&buf[0], 65, 5)
	println(C.strlen(&buf[0]))
	return unsafe { cstring_to_vstring(&buf[0]) }
}

fn fill() u64 {
	mut threads := [2]u64{}
	C.memset(&threads, 1, int(sizeof(threads)))
	return threads[1]
}

fn main() {
	mut words := [u32(1), 2, 3]
	store(mut words, 1, 20)
	println(words)
	println(text())
	println(fill())
}
