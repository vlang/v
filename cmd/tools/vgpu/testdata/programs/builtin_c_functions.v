#include <stdio.h>
#include <unistd.h>
#include <fcntl.h>
#include <sys/wait.h>
#include <dirent.h>
#include <sys/stat.h>
#include <sys/statvfs.h>
#include <sys/utsname.h>
#include <utime.h>

fn C.fopen(p &char, m &char) &C.FILE
fn C.fclose(f &C.FILE) int
fn C.fputs(s &char, f &C.FILE) int
fn C.fflush(f &C.FILE) int
fn C.freopen(p &char, m &char, f &C.FILE) &C.FILE
fn C.ftell(f &C.FILE) int
fn C.fwrite(p voidptr, s uint, n uint, f &C.FILE) uint
fn C.fork() i32
fn C.wait(status &i32) i32
fn C.waitpid(pid i32, status &i32, options i32) i32
fn C.getcwd(p &char, n uint) &char
fn C.fcntl(fd i32, cmd i32, arg i32) i32
fn C.opendir(p &char) voidptr
fn C.readdir(d voidptr) &C.dirent
fn C.closedir(d voidptr) i32
fn C.utime(p &char, t voidptr) i32
fn C.stat(p &char, st &C.stat) i32
fn C.statvfs(p &char, st &C.statvfs) i32
fn C.uname(u &C.utsname) i32
fn C.access(p &char, m i32) i32
fn C.sigaction(s i32, a voidptr, b voidptr) i32

struct Fl_ {
mut:
	cfile voidptr
	fd    int
}

fn case0() {
	mut f := Fl_{}
	f.cfile = C.fopen(c'/tmp/x_vg', c'w')
	C.fputs(c'abc', f.cfile)
	println(C.ftell(f.cfile))
	C.fflush(f.cfile)
	C.fclose(f.cfile)
}

fn case1() {
	f := C.fopen(c'/tmp/x_vg', c'w')
	x := Fl_{ cfile: f, fd: 3 }
	C.fclose(x.cfile)
	println(x.fd)
}

fn case2() {
	mut st := 5
	p := C.waitpid(-1, &st, 0)
	println(p)
}

fn case3() {
	mut st := 5
	p := C.waitpid(-1, 0, 0)
	println(p)
	println(C.wait(0))
}

fn case4() {
	mut st := i32(5)
	p := C.waitpid(-1, &st, 0)
	println(p)
}

fn case5() {
	println(C.fcntl(1, C.F_SETFD, C.FD_CLOEXEC))
	println(C.FD_CLOEXEC)
}

fn case6() {
	mut st := C.stat{}
	r := C.stat(c'/usr', &st)
	println(r)
}

fn case7() {
	C.fflush(C.stdout)
	C.fflush(C.stderr)
}

fn case8() {
	println(C.access(c'/usr', 0) == 0)
	C.fflush(0)
}

fn case9() {
	x := C.getcwd(0, 4096)
	println(x != unsafe { nil })
}

fn case10() {
	mut f := Fl_{}
	b := u8(65)
	f.cfile = C.fopen(c'/tmp/x_vg', c'w')
	println(C.fwrite(voidptr(&b), 1, 1, f.cfile))
	C.fclose(f.cfile)
}

fn case11() {
	mut f := Fl_{}
	f.cfile = C.fopen(c'/tmp/x_vg', c'w')
	mut c := &C.FILE(f.cfile)
	c = C.freopen(c'/tmp/x_vg2', c'w', f.cfile)
	f.cfile = c
	println(f.cfile != unsafe { nil })
	C.fclose(c)
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
	case5()
	case6()
	case7()
	case8()
	case9()
	case10()
	case11()
}
