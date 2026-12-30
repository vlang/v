// vtest build: linux && amd64

module main

import os
import v.util.vtest.native_fixture

// The C backend is the reference implementation of the language, so each of
// these programs must print the same lines and exit with the same code when
// built with the native amd64 backend. The cases are deterministic on purpose:
// no addresses, no hashing, no uninitialized memory.

const differential_compiler = os.join_path(os.vtmp_dir(), 'amd64_differential_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(differential_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('amd64', @VEXE, differential_compiler, args)
}

fn differential_case(name string, source string) {
	$if linux && amd64 {
		path := os.join_path(os.vtmp_dir(), 'amd64_diff_${name}_${os.getpid()}.v')
		base := path.all_before_last('.')
		c_output := base + '_c'
		native_output := base + '_native'
		defer {
			os.rm(path) or {}
			os.rm(c_output) or {}
			os.rm(native_output) or {}
		}
		os.write_file(path, source) or {
			assert false, '${name}: ${err}'
			return
		}
		for backend, output in {
			'c':     c_output
			'amd64': native_output
		} {
			compiled := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-cc',
				'cc', '-b', backend, '-o', output, path])
			assert compiled.exit_code == 0, '${name}: ${backend} build failed\n${compiled.output}'
		}
		reference := os.exec([c_output])
		native := os.exec([native_output])
		assert native.exit_code == reference.exit_code, '${name}: amd64 exit ${native.exit_code}, c exit ${reference.exit_code}\n${native.output}'
		assert native.output == reference.output, '${name}: output differs\namd64:\n${native.output}\nc:\n${reference.output}'
	}
}

fn test_native_void_closure_as_result_callback_matches_c() {
	differential_case('void_result_callback', r'module main
type Action = fn (x int) !
struct Target {
mut:
	hits int
}
type Update = fn (mut t Target) !
fn run(action Action) ! {
	action(7)!
}
fn change(mut t Target, update Update) ! {
	update(mut t)!
}
fn main() {
	run(fn (x int) {
		println(x)
	}) or { println("unexpected error") }
	mut t := Target{}
	change(mut t, fn (mut obj Target) {
		obj.hits = 9
	}) or { println("unexpected error") }
	println(t.hits)
	step := 7
	change(mut t, fn [step] (mut obj Target) {
		obj.hits += step
	}) or { println("unexpected error") }
	println(t.hits)
	run(fn (x int) ! {
		return error("expected")
	}) or { println(err.msg()) }
}
')
}

fn test_native_integer_arithmetic_matches_c() {
	differential_case('ints', r'module main
fn main() {
	println(u8(200) + 40)
	println(u32(0xdead) * 3)
	println(u64(1) << 40)
	println(i64(-7) / 2)
	println(i64(-7) % 2)
	println(7 / 2)
	println(-7 >> 1)
	println(u32(1) << 31)
}
')
}

fn test_native_casts_match_c() {
	differential_case('casts', r'module main
fn main() {
	println(u8(300 & 0xff))
	println(i16(-1))
	println(i64(i16(-2)))
	println(i64(0x7fffffff) * 2 + 1)
	println(u32(i64(0x12345678)))
	println(i8(i64(126)))
}
')
}

fn test_native_struct_fields_and_slices_match_c() {
	differential_case('structs', r'module main
struct Point {
mut:
	x int
	y int
}
fn main() {
	mut ps := [Point{x: 1, y: 2}, Point{x: 3, y: 4}, Point{x: 5, y: 6}]
	ps[1].x += 10
	for p in ps {
		println("${p.x},${p.y}")
	}
	view := ps[1..]
	println(view.len)
	println(view[0].x)
	mut tail := ps[2..]
	tail[0].y = 99
	println(ps[2].y)
}
')
}

fn test_native_strings_match_c() {
	differential_case('strings', r'module main
fn main() {
	s := "hello world"
	println(s.len)
	println(s[0..5])
	println(s.contains("world"))
	println(s + "!")
	println(s == "hello world")
	println(s[6])
	println("abc" < "abd")
	mut out := ""
	for i in 0 .. 4 {
		out += match i {
			0 { "a" }
			1 { "b" }
			2 { "c" }
		}
	}
	println(out)
}
')
}

fn test_native_enums_and_match_match_c() {
	differential_case('enums', r'module main
enum Color {
	red
	green
	blue
}
fn name(c Color) string {
	return match c {
		.red { "red" }
		.green { "green" }
		.blue { "blue" }
	}
}
fn main() {
	for c in [Color.red, Color.green, Color.blue] {
		println(name(c))
	}
	println(int(Color.blue))
}
')
}

fn test_native_options_match_c() {
	differential_case('options', r'module main
fn half(n int) ?int {
	if n % 2 != 0 {
		return none
	}
	return n / 2
}
fn main() {
	println(half(8) or { -1 })
	println(half(7) or { -1 })
	m := half(10) or { 0 }
	println(m)
}
')
}

fn test_native_loops_and_fn_pointers_match_c() {
	differential_case('loops', r'module main
fn add(a int, b int) int {
	return a + b
}
fn main() {
	mut total := 0
	for i in 0 .. 10 {
		if i % 3 == 0 {
			continue
		}
		total += i
	}
	println(total)
	f := add
	println(f(20, 22))
	mut n := 0
	for n < 5 {
		n++
	}
	println(n)
}
')
}

fn test_native_fixed_arrays_match_c() {
	differential_case('fixed_arrays', r'module main
fn replacement() [16]u8 {
	return [16]u8{init: u8(index + 1)}
}
fn replace(mut dst [16]u8) {
	dst = replacement()
}
fn main() {
	mut dst := [16]u8{}
	replace(mut dst)
	println(dst[0])
	println(dst[15])
	mut a := [4]int{}
	for i in 0 .. 4 {
		a[i] = i * i
	}
	for v in a {
		println(v)
	}
	b := [3]u8{init: 7}
	println(b[0] + b[2])
}
')
}

fn test_native_buffered_channels_and_atomics_match_c() {
	differential_case('channels', r'module main

import sync.stdatomic

fn send(ch chan int) {
	for i in 0 .. 100 {
		ch <- i
	}
	ch.close()
}

fn main() {
	ch := chan int{cap: 2}
	ch <- 10
	ch <- 20
	ch.close()
	println(<-ch)
	println(<-ch)
	println(ch.closed)
	messages := chan string{cap: 1}
	messages <- "hello"
	println(messages.len)
	println(<-messages)
	messages.close()
	values := chan int{cap: 4}
	t := spawn send(values)
	mut sum := 0
	for _ in 0 .. 100 {
		sum += <-values
	}
	t.wait()
	println(sum)
	mut n := u32(3)
	println(stdatomic.fetch_add_u32(&n, 7))
	println(stdatomic.fetch_sub_u32(&n, 2))
	println(stdatomic.compare_and_swap_u32(&n, 8, 1))
	println(stdatomic.swap_u32(&n, 2))
	println(stdatomic.load_u32(&n))
}
')
}

fn test_native_exit_code_matches_c() {
	differential_case('exit_code', r'module main
fn main() {
	println("before exit")
	exit(3)
}
')
}

fn test_native_comptime_method_runtime_branch_matches_c() {
	differential_case('comptime_method_runtime_branch', r'module main
struct App {}

fn (app &App) tags() []int {
	return [1]
}

fn (app &App) handler(x int) int {
	return x
}

fn collect[A](app &A, wanted string) []int {
	mut out := []int{}
	$for method in A.methods {
		if method.name == wanted {
			out << app.$method()
		}
	}
	return out
}

fn main() {
	println(collect(&App{}, "tags"))
	println(collect(&App{}, "handler"))
}
')
}

fn test_native_bulk_append_and_builder_ownership_match_c() {
	differential_case('slice_append', r'module main
import strings
fn main() {
	mut backing := "abcdef".bytes()
	// Keep spare capacity inside the borrowed view.
	mut view := unsafe { backing[1..5] }
	unsafe { view.len = 2 }
	view << [u8(88), u8(89)]
	println(backing.bytestr())
	println(view.bytestr())

	mut buf := strings.Builder(unsafe { backing[1..5] })
	buf.write_string("")
	backing[1] = u8(90)
	println(buf.str())
	buf.write_string("XY")
	println(backing.bytestr())
	println(buf.bytestr())

	mut owned := strings.new_builder(8)
	owned.write_string("abc")
	// Check the header cleared by the explicit release.
	unsafe { owned.free() }
	println(owned.len)
	println(owned.cap)
	println(owned.data == unsafe { nil })
}
')
}
