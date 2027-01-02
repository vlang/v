// C string literals as values, and the functions and marks of the C backend for strings.
fn C.wyhash(&u8, u64, u64, &u64) u64
fn C.wyhash64(u64, u64) u64

struct Names {
	first &char = unsafe { nil }
}

const shifted = 1 << bits
const bits = 9
const small = 1 << 3

fn hash(text string, seed u64) u64 {
	return C.wyhash(text.str, u64(text.len), seed, unsafe { &u64(voidptr(C._wyp)) })
}

fn result() &char {
	return c'result'
}

fn length(p &u8) int {
	return unsafe { vstrlen(p) }
}

fn take(n uint) int {
	return int(n)
}

fn take8(n u8) int {
	return int(n)
}

fn texts() {
	p := c'abcd'
	println(length(p))
	println(unsafe { p[3] })
	println(length(c''))
	println(isnil(voidptr(c'')))
	q := if p != unsafe { nil } { c'one\ttwo' } else { c'none' }
	println(unsafe { tos_clone(q) })
	s := Names{
		first: c'field'
	}
	all := [c'x', c'yy']
	println(unsafe { tos3(s.first) + tos3(result()) + tos_clone(all[1]) })
	println(unsafe { c'xyz'.vstring() })
}

fn marks() {
	number := arguments().len
	heap := number.str() + 'x'
	println('${'literal'.is_lit} ${heap.is_lit}')
	unsafe {
		c := string{
			str:    heap.str
			len:    2
			is_lit: 1
		}
		d := string{
			str: heap.str
			len: heap.len
		}
		e := string{
			str:    heap.str
			len:    1
			is_lit: -5
		}
		println('${c} ${c.is_lit} ${d} ${d.is_lit} ${e} ${e.is_lit} ${e == '1'} ${e.clone().is_lit}')
	}
}

fn main() {
	for s in ['', 'a', 'abcdefg', 'abcdefgh', 'abcdefghi', 'a longer text with many words in it'] {
		println(hash(s, 5))
	}
	println(C.wyhash64(3, 0xffffffffffffff01))
	println(C.wyhash64(0x123456789abcdef, 0xfedcba9876543210))
	texts()
	marks()
	n := 3
	println(take(shifted) + take8(small) + take(shifted * sizeof(u64)))
	println(u8(3) + small)
	println(small * u32(n))
}
