import os

fn C.getenv(name &char) &char

fn crt_names(environment &&u16) int {
	if environment == unsafe { nil } {
		return -1
	}
	mut i := 0
	for unsafe { environment[i] } != unsafe { nil } {
		i++
	}
	return i
}

fn environment_size() int {
	start := unsafe { &&char(voidptr(C.environ)) }
	if start == unsafe { nil } {
		return 0
	}
	mut i := 0
	for {
		x := unsafe { start[i] }
		if x == 0 {
			break
		}
		if unsafe { cstring_to_vstring(x) }.len == 0 {
			return -1
		}
		i++
	}
	return i
}

fn text_length(text string) int {
	mut buf := [64]u8{}
	for i, ch in text {
		buf[i] = ch
	}
	p := unsafe { &u8(&buf[0]) }
	return unsafe { vstrlen(p) + vstrlen_char(&char(&buf[0])) }
}

fn store(target voidptr, value int) {
	unsafe {
		mut p := &int(target)
		*p = value
	}
}

fn close_on_exec(fd int) int {
	C.fcntl(fd, C.F_SETFD, C.FD_CLOEXEC)
	return int(C.fcntl(fd, 1))
}

fn letters() string {
	mut buf := unsafe { &char(malloc_noscan(8)) }
	n := 2
	unsafe {
		buf[0] = 104
		buf[1] = 105
		buf[n] = 0
		return cstring_to_vstring(buf)
	}
}

fn release(mut values map[string]string) int {
	unsafe { (&map(&values)).free() }
	values = map[string]string{}
	mut list := ['a', 'b']
	unsafe { (&array(&list)).free() }
	list = ['c']
	return values.len + list.len
}

fn main() {
	mut values := {
		'a': 'b'
	}
	println(release(mut values))
	println(values.len)
	println(os.args.len)
	println(letters())
	println(crt_names(unsafe { nil }))
	pointers := [u64(8), 16, 0]
	println(crt_names(unsafe { &&u16(pointers.data) }))
	println(environment_size() > 0)
	println(text_length('hello'))
	narrow := [5]u16{}
	wide := [3]int{}
	bytes := [7]u8{}
	println('${sizeof(narrow)} ${sizeof(wide)} ${sizeof(bytes)}')
	mut words := uint(1)
	store(voidptr(&words), 7)
	println(words)
	mut n := 1
	store(voidptr(&n), 42)
	println(n)
	os.setenv('VGPU_LEAD', 'first', true)
	os.setenv('VGPU_LEAD', 'second', false)
	println(unsafe { cstring_to_vstring(C.getenv(c'VGPU_LEAD')) })
	println(unsafe { tos_clone(byteptr(C.getenv(c'VGPU_LEAD'))) })
	println(close_on_exec(0))
	println(os.getwd() == os.real_path('.'))
}
