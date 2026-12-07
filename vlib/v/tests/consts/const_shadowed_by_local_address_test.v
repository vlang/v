import os
import v.cmdexec

// A local or a parameter that has the name of a const of its module is the
// local for `&` too, also in a `$for` body: its address is not a reference to
// the const.
const shadowed_const_program = "const routes = 5
const count = 10

struct Counter {
mut:
	n int
}

const counter = Counter{123}

struct Fields {
	a int
	b string
}

fn address_of_parameter(routes []string) int {
	p := &routes
	return p.len
}

fn generic_field_routes[T]() []string {
	mut out := []string{}
	\$for field in T.fields {
		routes := ['a', 'b', 'c']
		p := &routes
		out << '\${field.name}:\${p.len}'
	}
	return out
}

fn field_routes() []string {
	mut out := []string{}
	\$for field in Fields.fields {
		\$if field.typ is string {
			routes := {
				'x': 1
			}
			p := &routes
			out << '\${field.name}:\${p.len}'
		} \$else {
			routes := [1, 2]
			p := &routes
			out << '\${field.name}:\${p.len}'
		}
	}
	return out
}

fn consts() string {
	return '\${routes} \${count} \${counter.n}'
}

fn check_addresses() {
	routes := [1, 2, 3]
	p := &routes
	println(p.len)
	count := 7
	pc := &count
	println(*pc)
	mut counter := Counter{1}
	mut counters := []&Counter{}
	counters << &counter
	counters[0].n = 2
	println(counter.n)
	println(address_of_parameter(['x']))
	println(generic_field_routes[Fields]())
	println(field_routes())
	println(consts())
}

const buf = [u16(1), 2, 3]!
const record = 1
struct Record {
	values [4]u16
}
struct Pair {
	head u8
	text string
}
fn measure(buf [8]u8) {
	println(sizeof(buf))
	println(sizeof(buf[0]))
	println(sizeof(buf[0] + int(1)) == sizeof(int))
}
fn constant_sizes() {
	println(sizeof(buf))
	println(sizeof(buf[0]))
}
// These option and result types are used only by sizeof and still need C typedefs.
fn wrapper_sizes() {
	println(sizeof(?u64) > sizeof(u64))
	println(sizeof(!string) > sizeof(string))
	println(sizeof(![2]Pair) > sizeof([2]Pair))
}
fn check_sizes() {
	buf := [8]u8{}
	record := Record{}
	println(sizeof(buf))
	println(sizeof(buf[0]))
	println(sizeof(record.values))
	measure(buf)
	constant_sizes()
	wrapper_sizes()
}

fn main() {
	check_addresses()
	check_sizes()
}
"

fn test_locals_shadowing_module_consts_keep_addresses_and_sizes() {
	root := os.join_path(os.vtmp_dir(), 'const_shadowed_by_local_address_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	program := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	os.write_file(source, shadowed_const_program)!
	// An ordinary program: the shadowing locals give warnings, and a test file
	// lowers its consts in its own way.
	mut flags := ['-no-retry-compilation', '-nocache', '-gc', 'none']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Reuse the Ubuntu shard's libc selection.
			flags << '-glibc'
		}
		if job == 'sanitize-memory-clang' {
			flags << ['-d', 'no_segfault_handler']
		}
	}
	build := cmdexec.run_with_timeout(@VEXE, [...flags, '-o', program, source], 120_000)
	assert build.exit_code == 0, build.output
	run := cmdexec.run_with_timeout(program, []string{}, 10_000)
	assert run.exit_code == 0, run.output
	address_output := ['3', '7', '2', '1', "['a:3', 'b:3']", "['a:2', 'b:1']", '5 10 123']
	size_output := ['8', '1', '8', '8', '1', 'true', '6', '2', 'true', 'true', 'true']
	assert run.output.replace('\r\n', '\n').split_into_lines() == [...address_output, ...size_output], run.output
}
