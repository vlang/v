import os

#include <dirent.h>
#include <sys/utsname.h>
#include <utime.h>

fn names(path string) []string {
	mut found := []string{}
	dir := unsafe { C.opendir(&char(path.str)) }
	if isnil(dir) {
		return found
	}
	mut entry := &C.dirent(unsafe { nil })
	for {
		entry = C.readdir(dir)
		if isnil(entry) {
			break
		}
		unsafe {
			start := &u8(&entry.d_name[0])
			if start[0] == `.` {
				continue
			}
			found << tos_clone(start) + ' ${entry.d_type} ${entry.d_namlen} ${entry.d_reclen >= 32}'
		}
	}
	C.closedir(dir)
	found.sort()
	return found
}

fn machine() string {
	mut text := ''
	unsafe {
		d := &C.utsname(malloc_noscan(int(sizeof(C.utsname))))
		if C.uname(d) >= 0 {
			text = cstring_to_vstring(d.sysname) + ' ' + cstring_to_vstring(d.machine)
		}
		free(d)
	}
	return text
}

fn touch(path string, actime i64, modtime i64) bool {
	u := C.utimbuf{actime, modtime}
	return C.utime(&char(path.str), &u) == 0
}

fn size(path string) i64 {
	st := &C.stat{}
	unsafe {
		if C.stat(&char(path.str), st) != 0 {
			return -1
		}
	}
	return i64(st.st_size)
}

fn main() {
	dir := '/tmp/vgpu_c_records_${os.getpid()}'
	os.mkdir(dir) or { panic(err) }
	path := dir + '/data.txt'
	os.write_file(path, 'hello') or { panic(err) }
	os.mkdir(dir + '/folder') or { panic(err) }
	println(names(dir))
	println(names(dir + '/missing'))
	println(machine())
	println(touch(path, 1000, 2000000000))
	println(os.file_last_mod_unix(path))
	println(touch(path + 'x', 1, 2))
	println(size(path))
	println(size(path + 'x'))
	usage := os.disk_usage(dir.clone()) or { panic(err) }
	println('${usage.total >= usage.available} ${usage.total > u64(1) << 30} ${usage.used <= usage.total}')
	println(sizeof(C.utsname))
	os.rm(path) or { panic(err) }
	os.rmdir(dir + '/folder') or { panic(err) }
	os.rmdir(dir) or { panic(err) }
}
