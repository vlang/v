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
	return if kind == 0 {
		error('map key does not exist')
	} else {
		error(if kind == 4 { '' } else { 'none' }) // 4 is a slice
	}
}

// vgpu_unset ends main() when '!' or '?' follows a value that is missing. The value 2 is an option.
@[noreturn]
fn vgpu_unset(kind int) {
	match kind {
		0 { panic('map key does not exist') }
		1, 4 { panic('result not set ()') }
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
pub fn vcalloc(n int) &u8 {
	p := unsafe { malloc(n) }
	unsafe { C.memset(p, 0, uint(n)) }
	return p
}

// vcalloc_noscan allocates n zeroed bytes without pointers.
pub fn vcalloc_noscan(n int) &u8 {
	return unsafe { vcalloc(n) }
}

// vcalloc_heap allocates n zeroed bytes.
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

// tos returns the text of len bytes at s, which stays its .str.
@[unsafe]
pub fn tos(s &u8, len int) string {
	if isnil(s) {
		panic('tos(): nil string')
	}
	return flagged_string(s, len, 0)
}

// tos2 returns the text up to a zero byte.
@[unsafe]
pub fn tos2(s &u8) string {
	if isnil(s) {
		panic('tos2: nil string')
	}
	return flagged_string(s, unsafe { vstrlen(s) }, 0)
}

// tos_clone returns a copy of the text up to a zero byte.
@[unsafe]
pub fn tos_clone(const_s &u8) string {
	return unsafe { cstring_to_vstring(&char(const_s)) }
}

// tos3 returns the text up to a zero byte.
@[unsafe]
pub fn tos3(s &char) string {
	if isnil(s) {
		panic('tos3: nil string')
	}
	return flagged_string(&u8(s), unsafe { vstrlen_char(s) }, 0)
}

// tos4 returns the text up to a zero byte or an empty string for nil.
@[unsafe]
pub fn tos4(s &u8) string {
	if isnil(s) {
		return ''
	}
	return flagged_string(s, unsafe { vstrlen(s) }, 0)
}

// tos5 returns the text up to a zero byte or an empty string for nil.
@[unsafe]
pub fn tos5(s &char) string {
	if isnil(s) {
		return ''
	}
	return flagged_string(&u8(s), unsafe { vstrlen_char(s) }, 0)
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

// copy_u16 is copy for arrays with elements of 2 bytes.
pub fn copy_u16(mut dst []u16, src []u16) int {
	n := if dst.len < src.len { dst.len } else { src.len }
	source := src[..n].clone()
	for i in 0 .. n {
		dst[i] = source[i]
	}
	return n
}

// copy_u32 is copy for arrays with elements of 4 bytes.
pub fn copy_u32(mut dst []u32, src []u32) int {
	n := if dst.len < src.len { dst.len } else { src.len }
	source := src[..n].clone()
	for i in 0 .. n {
		dst[i] = source[i]
	}
	return n
}

// copy_u64 is copy for arrays with elements of 8 bytes.
pub fn copy_u64(mut dst []u64, src []u64) int {
	n := if dst.len < src.len { dst.len } else { src.len }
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

// bytes_pointer_vstring returns the text up to a zero byte.
@[unsafe]
fn bytes_pointer_vstring(s &u8) string {
	return flagged_string(s, unsafe { vstrlen(s) }, 0)
}

// bytes_pointer_vstring_with_len returns the text of len bytes.
@[unsafe]
fn bytes_pointer_vstring_with_len(s &u8, len int) string {
	return flagged_string(s, len, 0)
}

// bytes_pointer_vstring_literal returns the text up to a zero byte.
@[unsafe]
fn bytes_pointer_vstring_literal(s &u8) string {
	return flagged_string(s, unsafe { vstrlen_char(&char(s)) }, 1)
}

// bytes_pointer_vstring_literal_with_len returns the text of len bytes.
@[unsafe]
fn bytes_pointer_vstring_literal_with_len(s &u8, len int) string {
	return flagged_string(s, len, 1)
}

// chars_pointer_vstring returns the text up to a zero byte.
@[unsafe]
fn chars_pointer_vstring(s &char) string {
	return flagged_string(&u8(s), unsafe { vstrlen_char(s) }, 0)
}

// chars_pointer_vstring_with_len returns the text of len bytes.
@[unsafe]
fn chars_pointer_vstring_with_len(s &char, len int) string {
	return flagged_string(&u8(s), len, 0)
}

// chars_pointer_vstring_literal returns the text up to a zero byte.
@[unsafe]
fn chars_pointer_vstring_literal(s &char) string {
	return flagged_string(&u8(s), unsafe { vstrlen_char(s) }, 1)
}

// chars_pointer_vstring_literal_with_len returns the text of len bytes.
@[unsafe]
fn chars_pointer_vstring_literal_with_len(s &char, len int) string {
	return flagged_string(&u8(s), len, 1)
}

fn C._NSGetArgc() voidptr
fn C._NSGetArgv() voidptr

// arguments returns the command line arguments after the name of the program.
pub fn arguments() []string {
	mut res := []string{}
	unsafe {
		count := int(*(&i32(C._NSGetArgc())))
		argv := &u64(voidptr(*(&u64(C._NSGetArgv()))))
		for i in 0 .. count {
			res << cstring_to_vstring(&char(voidptr(argv[i])))
		}
	}
	return res
}

// vcurrent_hash returns the commit of the compiler.
pub fn vcurrent_hash() string {
	return @VCURRENTHASH
}

// v_gettid returns an identifier of the thread.
pub fn v_gettid() u64 {
	mut tid := u64(0)
	C.pthread_threadid_np(unsafe { nil }, &tid)
	return tid
}

// utf32_to_str_no_malloc writes the UTF-8 encoding of the rune and a zero byte to buf.
@[unsafe]
pub fn utf32_to_str_no_malloc(code u32, mut buf &u8) string {
	text := rune(if code > 0x10ffff || (code >= 0xd800 && code < 0xe000) {
		0xfffd
	} else {
		int(code)
	}).str()
	unsafe { C.memcpy(buf, text.str, uint(text.len + 1)) }
	return text
}

// utf32_decode_to_buffer writes the UTF-8 encoding of the rune to buf.
@[unsafe]
pub fn utf32_decode_to_buffer(code u32, mut buf &u8) int {
	text := rune(if code > 0x10ffff || (code >= 0xd800 && code < 0xe000) {
		0xfffd
	} else {
		int(code)
	}).str()
	unsafe { C.memcpy(buf, text.str, uint(text.len)) }
	return text.len
}

// string_from_wide returns the text of UTF-16 units up to a zero.
@[unsafe]
pub fn string_from_wide(wstr &u16) string {
	mut len := 0
	for unsafe { wstr[len] } != 0 {
		len++
	}
	return unsafe { string_from_wide2(wstr, len) }
}

// string_from_wide2 returns the text of len UTF-16 units. An unpaired surrogate keeps its three bytes.
@[unsafe]
pub fn string_from_wide2(wstr &u16, len int) string {
	mut text := []u8{}
	mut i := 0
	for i < len {
		unit := int(unsafe { wstr[i] })
		i++
		if unit >= 0xd800 && unit < 0xdc00 && i < len {
			low := int(unsafe { wstr[i] })
			if low >= 0xdc00 && low < 0xe000 {
				text << rune(0x10000 + ((unit - 0xd800) << 10) + low - 0xdc00).str().bytes()
				i++
				continue
			}
		}
		if unit >= 0xd800 && unit < 0xe000 {
			text << u8(0xe0 | (unit >> 12))
			text << u8(0x80 | ((unit >> 6) & 0x3f))
			text << u8(0x80 | (unit & 0x3f))
		} else {
			text << rune(unit).str().bytes()
		}
	}
	return text.bytestr()
}

fn C.statvfs(const_path &char, buf &C.statvfs) i32

// vstrlen returns the length of the C string s.
@[unsafe]
pub fn vstrlen(s &u8) int {
	return int(unsafe { C.strlen(&char(s)) })
}

// vstrlen_char returns the length of the C string s.
@[unsafe]
pub fn vstrlen_char(s &char) int {
	return int(unsafe { C.strlen(s) })
}

// ArrayFlags has the flags of an array. Only is_slice and nogrow have an effect here.
@[flag]
pub enum ArrayFlags {
	noslices
	noshrink
	nogrow
	nofree
	managed
	noscan_data
	is_slice
}

struct ArrayHeader {
	data         voidptr
	offset       int
	len          int
	cap          int
	flags        ArrayFlags
	element_size int
}

struct StringHeader {
	str    &u8 = c''
	len    int
	is_lit int
}

// array_of_header makes the array that an array{} literal describes. It shares the memory at
// header.data. The last word of its header stands for the one in front of a buffer.
fn array_of_header(header &ArrayHeader, size int) voidptr {
	if header.len > 0 && header.element_size != size {
		panic('array.element_size does not match the element type')
	}
	unsafe {
		array := &u64(C.malloc(40))
		array[0] = u64(header.len)
		array[1] = u64(header.data)
		array[2] = u64(header.cap)
		array[3] = (u64(header.data) - u64(voidptr(array)) - 40) << 8 | u64(int(header.flags))
		array[4] = 0
		return voidptr(array)
	}
}

// change_array_flags gives the array in a slot a header with other flags.
fn change_array_flags(slot &voidptr, cleared u64, added u64) {
	unsafe {
		old := &u64(*slot)
		array := &u64(C.malloc(32))
		C.memcpy(voidptr(array), voidptr(old), 32)
		array[3] = (array[3] & ~cleared) | added
		*slot = voidptr(array)
	}
}

// bytes_at makes an array that shares the len bytes at data, for data.vbytes(len).
fn bytes_at(data voidptr, len int) voidptr {
	if len < 0 {
		panic('vbytes: negative length: ${len}')
	}
	return unsafe {
		array_of_header(&ArrayHeader{
			element_size: 1
			data:         data
			len:          len
			cap:          len
		}, 1)
	}
}

// string_of_header copies the bytes that a string{} literal describes, and keeps their address.
fn string_of_header(header &StringHeader) string {
	return flagged_string(header.str, header.len, header.is_lit)
}

// flagged_string copies len bytes at p to a string that keeps p and the flag in front of it. Bit 1 of
// its address, which is clear in other strings, tells that they are there.
fn flagged_string(p &u8, len int, flag int) string {
	unsafe {
		block := &u8(C.malloc(uint(len + 19)))
		*(&u64(voidptr(block))) = u64(p)
		*(&i32(voidptr(block + 8))) = i32(flag)
		C.memcpy(voidptr(block + 14), voidptr(&len), 4)
		if len > 0 {
			C.memcpy(voidptr(block + 18), voidptr(p), uint(len))
		}
		C.memset(voidptr(block + 18 + len), 0, 1)
		text := voidptr(block + 18)
		return *(&string(voidptr(&text)))
	}
}

fn C._dyld_get_image_header(index u32) voidptr

// string_is_lit returns the field is_lit of the string: the value that a string{} literal gave it, or
// whether the text is part of the program.
fn string_is_lit(text voidptr) int {
	unsafe {
		if u64(text) & 2 != 0 {
			return int(*(&i32(voidptr(&u8(text) - 10))))
		}
		// The code is in the segment __TEXT, which starts at the header of the program.
		start := &u8(C._dyld_get_image_header(0))
		mut command := start + 32
		for *(&u32(voidptr(command))) != 0x19 || command[10] != `T` {
			command = command + int(*(&u32(voidptr(command + 4))))
		}
		size := *(&u64(voidptr(command + 32)))
		return int(u64(text) >= u64(start) && u64(text) - u64(start) < size)
	}
}

const vgpu_wyp = [u64(0x2d358dccaa6c78a5), 0x8bb84b93962eacc9, 0x4b33a62ed433d4a3, 0x4d5a2da51de1aa47]

// c__wyp is the table of seeds that the C backend writes for wyhash().
fn c__wyp() voidptr {
	return unsafe { voidptr(&vgpu_wyp[0]) }
}

fn vgpu_wymix(a u64, b u64) u64 {
	low := (a & 0xffffffff) * (b & 0xffffffff)
	middle := (a >> 32) * (b & 0xffffffff) + (low >> 32)
	middle2 := (a & 0xffffffff) * (b >> 32) + (middle & 0xffffffff)
	return (a * b) ^ ((a >> 32) * (b >> 32) + (middle >> 32) + (middle2 >> 32))
}

// c_wyhash64 and c_wyhash are the functions that the C backend writes.
fn c_wyhash64(a u64, b u64) u64 {
	return vgpu_wymix(a ^ u64(0x2d358dccaa6c78a5), 0xa0761d6478bd642f) ^ vgpu_wymix(b ^ u64(0x8bb84b93962eacc9), 0xe7037ed1a0b428db)
}

fn c_wyhash(key voidptr, len u64, seed u64, secret &u64) u64 {
	mut hash := seed ^ unsafe { secret[0] } ^ (len * u64(0x9e3779b97f4a7c15))
	mut at := u64(key)
	end := at + len
	for end - at >= 8 {
		hash = (hash ^ unsafe { *(&u64(voidptr(at))) }) * u64(0xa0761d6478bd642f)
		hash ^= hash >> 29
		at += 8
	}
	if at < end {
		mut word := u64(0)
		for i in at .. end {
			word |= u64(unsafe { *(&u8(voidptr(i))) }) << ((i - at) * 8)
		}
		hash = (hash ^ word) * u64(0xe7037ed1a0b428db)
		hash ^= hash >> 29
	}
	hash *= u64(0x8ebc6af09c88c6e3)
	hash ^= hash >> 32
	hash *= u64(0x589965cc75374cc3)
	return hash ^ (hash >> 29)
}

// c_V_COMMIT_HASH stands for the C macro, which is empty unless the build of the compiler defines it.
fn c_V_COMMIT_HASH() voidptr {
	return voidptr(c'')
}

// prealloc_discard_pages does nothing without -prealloc.
@[unsafe]
pub fn prealloc_discard_pages(start voidptr, size uint) {
}

// prealloc_scope_owns is always false, as there are no scopes without -prealloc.
@[unsafe]
pub fn prealloc_scope_owns(scope_ptr voidptr, ptr voidptr) bool {
	return false
}
