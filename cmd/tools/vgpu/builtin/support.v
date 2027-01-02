module builtin

// Functions of vlib/builtin that the Metal compiler itself does not know. Each one
// keeps the signature and the behaviour of the original. The sources of vlib/builtin
// cannot be used: they depend on the memory layout that the C backend gives to strings
// and arrays.

pub type FnExitCb = fn ()

fn C.atexit(cb voidptr) i32
fn C.fseek(stream &C.FILE, offset C.ptrdiff_t, whence i32) i32
fn C.ftell(stream &C.FILE) C.ptrdiff_t
fn C.dlsym(handle voidptr, name &char) voidptr
fn C.atomic_load_ptr(ptr voidptr) voidptr
fn C.pthread_threadid_np(thread voidptr, id &u64) i32
fn C._NSGetEnviron() voidptr
fn C.write(fd i32, buf voidptr, count uint) isize

@[unsafe]
fn C.memcpy(dest voidptr, const_src voidptr, n uint) voidptr

@[unsafe]
fn C.memcmp(const_s1 voidptr, const_s2 voidptr, n uint) i32

@[unsafe]
fn C.memmove(dest voidptr, const_src voidptr, n uint) voidptr

@[unsafe]
fn C.memset(str voidptr, c i32, n uint) voidptr

@[unsafe]
fn C.memchr(str voidptr, c i32, n uint) voidptr

@[unsafe]
fn C.memmem(haystack voidptr, haystacklen uint, needle voidptr, needlelen uint) voidptr

fn C.calloc(uint, uint) voidptr
fn C.atoi(&char) i32

@[unsafe]
fn C.malloc(uint) voidptr

fn C.realloc(a voidptr, b uint) voidptr
fn C.free(ptr voidptr)

@[unsafe]
fn C.mmap(addr_length voidptr, length uint, prot i32, flags i32, fd i32, offset C.ptrdiff_t) voidptr

@[unsafe]
fn C.munmap(addr_length voidptr, len uint) i32

@[unsafe]
fn C.mprotect(addr_length voidptr, len uint, prot i32) i32

fn C.aligned_alloc(align uint, size uint) voidptr
fn C.exit(code i32)

@[unsafe]
fn C.strlen(const_s &char) uint

fn C.popen(c &char, t &char) voidptr
fn C.proc_pidpath(i32, voidptr, i32) i32
fn C.realpath(const_path &char, resolved_path &char) &char
fn C.chmod(path &char, mode u32) i32
fn C.printf(const_format &char, opt ...voidptr) i32
fn C.dprintf(fd i32, const_format &char, opt ...voidptr) i32
fn C.fprintf(fstream &C.FILE, const_format &char, opt ...voidptr) i32

@[unsafe]
fn C.sprintf(str &char, const_format &char, opt ...voidptr) i32

@[unsafe]
fn C.snprintf(str &char, size uint, const_format &char, opt ...voidptr) i32

@[unsafe]
fn C.sscanf(str &char, const_format &char, opt ...voidptr) i32

fn C.puts(const_msg &char) i32
fn C.fputs(msg &char, fstream &C.FILE) i32
fn C.fflush(fstream &C.FILE) i32
fn C.fopen(const_filename &char, const_mode &char) &C.FILE
fn C.fileno(&C.FILE) i32
fn C.fread(ptr voidptr, item_size uint, items uint, stream &C.FILE) uint
fn C.fwrite(const_ptr voidptr, item_size uint, items uint, stream &C.FILE) uint
fn C.fclose(stream &C.FILE) i32
fn C.pclose(stream &C.FILE) i32
fn C.open(path &char, flags i32, mode ...int) i32
fn C.close(fd i32) i32

@[unsafe]
fn C.strrchr(s &char, c i32) &char

@[unsafe]
fn C.strchr(s &char, c i32) &char

@[unsafe]
fn C.strstr(const_haystack &char, const_needle &char) &char

fn C.getpid() i32
fn C.getuid() i32
fn C.geteuid() i32

@[unsafe]
fn C.system(cmd &char) i32

fn C.execve(cmd_path &char, args voidptr, envs voidptr) i32
fn C.execvp(cmd_path &char, args &&char) i32

@[unsafe]
fn C.strcmp(const_s1 &char, const_s2 &char) i32

fn C.fork() i32
fn C.wait(status &int) i32
fn C.waitpid(pid i32, status &int, options i32) i32
fn C.kill(pid i32, sig i32) i32

@[unsafe]
fn C.setenv(const_name &char, const_value &char, overwrite i32) i32

fn C.unsetenv(&char) i32
fn C.access(path &char, amode i32) i32
fn C.remove(filename &char) i32
fn C.rmdir(path &char) i32
fn C.chdir(path &char) i32
fn C.rewind(stream &C.FILE) i32
fn C.ftell(&C.FILE) C.ptrdiff_t

@[unsafe]
fn C.stat(path &char, buf voidptr) i32

fn C.lstat(path &char, buf &C.stat) i32
fn C.rename(old_filename &char, new_filename &char) i32
fn C.fgets(str &char, n i32, stream &C.FILE) &char
fn C.feof(stream &C.FILE) i32
fn C.ferror(stream &C.FILE) i32
fn C.fgetpos(&C.FILE, voidptr) i32
fn C.getcwd(buf &char, size uint) &char
fn C.sleep(seconds u32) u32
fn C.usleep(usec u32) i32
fn C.opendir(path &char) &C.DIR
fn C.closedir(dirp &C.DIR) i32

@[unsafe]
fn C.mkdir(path &char, mode u32) i32

fn C.rand() i32
fn C.srand(seed u32)
fn C.atof(str &char) f64
fn C.tolower(c i32) i32
fn C.toupper(c i32) i32
fn C.isspace(c i32) i32
fn C.getchar() i32
fn C.putchar(i32) i32

@[unsafe]
fn C.strdup(s &char) &char

@[unsafe]
fn C.strncasecmp(s &char, s2 &char, n i32) i32

@[unsafe]
fn C.strcasecmp(s &char, s2 &char) i32

@[unsafe]
fn C.strncmp(s &char, s2 &char, n uint) i32

fn C.strerror(i32) &char
fn C.isatty(fd i32) i32

@[unsafe]
fn C.sysctl(name &i32, namelen u32, oldp voidptr, oldlenp voidptr, newp voidptr, newlen uint) i32

fn C.pthread_create(thread voidptr, attr voidptr, start_routine voidptr, arg voidptr) i32
fn C.pthread_join(thread voidptr, retval voidptr) i32
fn C.pthread_attr_init(attr voidptr) i32
fn C.pthread_attr_setstacksize(attr voidptr, stacksize uint) i32
fn C.pthread_attr_destroy(attr voidptr) i32
fn C.pthread_mutex_init(voidptr, voidptr) i32
fn C.pthread_mutex_lock(voidptr) i32
fn C.pthread_mutex_unlock(voidptr) i32
fn C.pthread_mutex_destroy(voidptr) i32
fn C.pthread_cond_init(voidptr, voidptr) i32
fn C.pthread_cond_signal(voidptr) i32
fn C.pthread_cond_wait(voidptr, voidptr) i32
fn C.pthread_cond_timedwait(voidptr, voidptr, voidptr) i32
fn C.pthread_cond_destroy(voidptr) i32
fn C.read(fd i32, buf voidptr, count uint) i32
fn C.pipe(pipefds &i32) i32
fn C.dup2(oldfd i32, newfd i32) i32
fn C.fcntl(fd i32, cmd i32, arg ...voidptr) i32
fn C._exit(code i32)

@[unsafe]
fn C.signal(sig i32, handler voidptr) voidptr

@[unsafe]
fn C.sysconf(name i32) i32

fn C.abort()
fn C.getenv(const_name &char) &char
fn C.pow(x f64, y f64) f64
fn C.fabs(x f64) f64
fn C.floor(x f64) f64
fn C.ceil(x f64) f64
fn C.__error() &i32
fn C.pthread_equal(t1 voidptr, t2 voidptr) i32
fn C.pthread_detach(thread voidptr) i32
fn C.clock() i64
fn C.clock_gettime(clock_id i32, tp voidptr) i32
fn C.gettimeofday(tv &C.timeval, tz &C.timezone) i32

// int_min returns the smallest of a and b.
pub fn int_min(a int, b int) int {
	return if a < b { a } else { b }
}

// int_max returns the largest of a and b.
pub fn int_max(a int, b int) int {
	return if a > b { a } else { b }
}

// flush_stdout writes the buffered output.
pub fn flush_stdout() {
	C.fflush(unsafe { nil })
}

// flush_stderr writes the buffered output.
pub fn flush_stderr() {
	C.fflush(unsafe { nil })
}

fn write_text(fd i32, s string) {
	C.fflush(unsafe { nil })
	mut at := 0
	for at < s.len {
		n := unsafe { C.write(fd, voidptr(s.str + at), uint(s.len - at)) }
		if n <= 0 {
			break
		}
		at += int(n)
	}
}

// print writes s to stdout.
pub fn print(s string) {
	write_text(1, s)
}

// eprint writes s to stderr.
pub fn eprint(s string) {
	write_text(2, s)
}

// panic reports s and ends the program.
@[noreturn]
pub fn panic(s string) {
	write_text(2, 'V panic: ' + s + '\n')
	exit(1)
}

// vgpu_missing returns the error of an index without an element: 0 for a map and 1 for the others.
fn vgpu_missing(kind int) IError {
	return if kind == 0 { error('map key does not exist') } else { error('none') }
}

// vgpu_unset ends main() when '!' or '?' follows a value that is missing. The value 2 is an option.
@[noreturn]
fn vgpu_unset(kind int) {
	match kind {
		0 { panic('map key does not exist') }
		1 { panic('result not set ()') }
		else { panic('option not set ()') }
	}
}

// panic_n adds a number to the message of a panic.
@[noreturn]
pub fn panic_n(s string, number1 i64) {
	panic('${s}${number1}')
}

// panic_n2 adds two numbers to the message of a panic.
@[noreturn]
pub fn panic_n2(s string, number1 i64, number2 i64) {
	panic('${s}${number1}, ${number2}')
}

// utf8_char_len returns the length of a code point that starts with b.
pub fn utf8_char_len(b u8) int {
	shift := int(b >> 3) & 0x1e
	return int(((u32(0xe5000000) >> u32(shift)) & 3) + 1)
}

// malloc allocates n bytes.
@[unsafe]
pub fn malloc(n int) &u8 {
	if n < 0 {
		panic('malloc(${n} < 0)')
	}
	if n == 0 {
		return unsafe { nil }
	}
	p := unsafe { &u8(C.malloc(uint(n))) }
	if isnil(p) {
		panic('malloc(${n}) failed')
	}
	return p
}

// malloc_noscan allocates n bytes without pointers.
@[unsafe]
pub fn malloc_noscan(n int) &u8 {
	return unsafe { malloc(n) }
}

// vcalloc allocates n zeroed bytes.
@[unsafe]
pub fn vcalloc(n int) &u8 {
	p := unsafe { malloc(n) }
	unsafe { C.memset(p, 0, uint(n)) }
	return p
}

// vcalloc_noscan allocates n zeroed bytes without pointers.
@[unsafe]
pub fn vcalloc_noscan(n int) &u8 {
	return unsafe { vcalloc(n) }
}

// vcalloc_heap allocates n zeroed bytes.
@[unsafe]
pub fn vcalloc_heap(n int) &u8 {
	return unsafe { vcalloc(n) }
}

// memdup copies sz bytes.
@[unsafe]
pub fn memdup(src voidptr, sz int) voidptr {
	if sz == 0 {
		return unsafe { voidptr(vcalloc(1)) }
	}
	p := unsafe { voidptr(malloc(sz)) }
	return unsafe { C.memcpy(p, src, uint(sz)) }
}

// free does nothing. Strings, arrays and maps share their storage with other
// values in programs of this compiler.
@[unsafe]
pub fn free(ptr voidptr) {
}

// vmemcpy copies n bytes.
@[unsafe]
pub fn vmemcpy(dest voidptr, const_src voidptr, n int) voidptr {
	if n == 0 || is_null_page(dest) || is_null_page(const_src) {
		return dest
	}
	return unsafe { C.memcpy(dest, const_src, uint(n)) }
}

// vmemmove copies n bytes that may overlap.
@[unsafe]
pub fn vmemmove(dest voidptr, const_src voidptr, n int) voidptr {
	if n == 0 || is_null_page(dest) || is_null_page(const_src) {
		return dest
	}
	return unsafe { C.memmove(dest, const_src, uint(n)) }
}

// vmemcmp compares n bytes.
@[unsafe]
pub fn vmemcmp(const_s1 voidptr, const_s2 voidptr, n int) int {
	if n == 0 || is_null_page(const_s1) || is_null_page(const_s2) {
		return 0
	}
	return int(unsafe { C.memcmp(const_s1, const_s2, uint(n)) })
}

// vmemset fills n bytes.
@[unsafe]
pub fn vmemset(s voidptr, c int, n int) voidptr {
	if n == 0 || is_null_page(s) {
		return s
	}
	return unsafe { C.memset(s, i32(c), uint(n)) }
}

fn is_null_page(p voidptr) bool {
	return u64(p) <= 0xffff
}

// tos returns the text of len bytes.
@[unsafe]
pub fn tos(s &u8, len int) string {
	if isnil(s) {
		panic('tos(): nil string')
	}
	p := unsafe { malloc(len + 1) }
	unsafe { C.memcpy(voidptr(p), voidptr(s), uint(len)) }
	unsafe { C.memset(voidptr(p + len), 0, 1) }
	// The text can contain zero bytes.
	mut text := unsafe { cstring_to_vstring(&char(p)) }
	for text.len < len {
		at := text.len + 1
		text += [u8(0)].bytestr() + unsafe { cstring_to_vstring(&char(p + at)) }
	}
	return text
}

// tos2 returns the text up to a zero byte.
@[unsafe]
pub fn tos2(s &u8) string {
	if isnil(s) {
		panic('tos2: nil string')
	}
	return unsafe { cstring_to_vstring(&char(s)) }
}

// tos_clone returns a copy of the text up to a zero byte.
@[unsafe]
pub fn tos_clone(const_s &u8) string {
	return unsafe { tos2(const_s) }
}

// tos3 returns the text up to a zero byte.
@[unsafe]
pub fn tos3(s &char) string {
	if isnil(s) {
		panic('tos3: nil string')
	}
	return unsafe { cstring_to_vstring(s) }
}

// tos4 returns the text up to a zero byte or an empty string for nil.
@[unsafe]
pub fn tos4(s &u8) string {
	if isnil(s) {
		return ''
	}
	return unsafe { cstring_to_vstring(&char(s)) }
}

// tos5 returns the text up to a zero byte or an empty string for nil.
@[unsafe]
pub fn tos5(s &char) string {
	if isnil(s) {
		return ''
	}
	return unsafe { cstring_to_vstring(s) }
}

// panic_error_number adds the description of a C error number to the message of a panic.
@[noreturn]
pub fn panic_error_number(basestr string, errnum int) {
	panic(basestr + unsafe { cstring_to_vstring(C.strerror(i32(errnum))) })
}

// ptr_str returns the address in hexadecimal digits.
pub fn ptr_str(ptr voidptr) string {
	digits := '0123456789abcdef'
	mut n := u64(ptr)
	mut text := ''
	for {
		at := int(n % 16)
		text = digits[at..at + 1] + text
		n = n / 16
		if n == 0 {
			break
		}
	}
	return text
}

// The variables of the C library are found at run time: the objects of this
// compiler have no data relocations.
fn c_stdin() voidptr {
	return C.atomic_load_ptr(C.dlsym(C.MAP_FAILED, c'__stdinp'))
}

fn c_stdout() voidptr {
	return C.atomic_load_ptr(C.dlsym(C.MAP_FAILED, c'__stdoutp'))
}

fn c_stderr() voidptr {
	return C.atomic_load_ptr(C.dlsym(C.MAP_FAILED, c'__stderrp'))
}

fn c_environ() voidptr {
	return C.atomic_load_ptr(C._NSGetEnviron())
}

// at_exit registers a callback for the normal end of the process.
pub fn at_exit(cb FnExitCb) ! {
	res := C.atexit(cb)
	if res != 0 {
		return error_with_code('at_exit failed', int(res))
	}
}

// copy copies the bytes that fit from `src` to `dst`, and returns their number.
pub fn copy(mut dst []u8, src []u8) int {
	n := if dst.len < src.len { dst.len } else { src.len }
	// The arrays can share their bytes.
	source := src[..n].clone()
	for i in 0 .. n {
		dst[i] = source[i]
	}
	return n
}

// memdup_noscan is memdup for memory without pointers.
@[unsafe]
pub fn memdup_noscan(src voidptr, sz int) voidptr {
	return unsafe { memdup(src, sz) }
}

// malloc_uncollectable is malloc, because there is no collector.
@[unsafe]
pub fn malloc_uncollectable(n int) &u8 {
	return unsafe { malloc(n) }
}
