import runtime

#include <dirent.h>

fn first_names(path string) int {
	dir := unsafe { C.opendir(&char(path.str)) }
	if isnil(dir) {
		return -1
	}
	mut dots := 0
	for {
		entry := unsafe { C.readdir(dir) }
		if isnil(entry) {
			break
		}
		mut bytes := []u8{cap: 256}
		for index in 0 .. 256 {
			byte := unsafe { u8(entry.d_name[index]) }
			if byte == 0 {
				break
			}
			bytes << byte
		}
		if bytes.bytestr() in ['.', '..'] {
			dots++
		}
	}
	C.closedir(dir)
	return dots
}

fn main() {
	println(first_names('/usr'))
	println(first_names('/missing'))
	used := runtime.used_memory() or { 0 }
	println(used > 100000)
}
