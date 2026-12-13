// `iface as Concrete` and `iface as &Concrete` check the dynamic type of the value at
// run time, and panic like a failed sum type `as` cast when it is another type.
import os

interface Animal {
	name() string
}

struct Dog {
	n string
}

fn (d Dog) name() string {
	return d.n
}

struct Cat {
	lives int
	n     string
}

fn (c Cat) name() string {
	return c.n
}

struct RefDog {
mut:
	n string
}

fn (d &RefDog) name() string {
	return d.n
}

struct MyError {
	Error
	code int
}

fn fail_with_my_error() ! {
	return MyError{
		code: 7
	}
}

fn test_as_value_of_the_stored_type() {
	a := Animal(Dog{'rex'})
	d := a as Dog
	assert d.n == 'rex'
	c := Animal(Cat{9, 'tom'}) as Cat
	assert c.lives == 9
	assert c.n == 'tom'
}

fn test_as_pointer_reads_the_stored_object() {
	mut a := Animal(&RefDog{'rex'})
	mut d := a as &RefDog
	assert d.n == 'rex'
	d.n = 'max'
	assert a.name() == 'max'
	v := Animal(Dog{'fido'})
	p := v as &Dog
	assert p.n == 'fido'
}

fn test_as_inside_smartcast() {
	a := Animal(Dog{'rex'})
	mut seen := false
	if a is Dog {
		d := a as Dog
		assert d.n == 'rex'
		p := a as &Dog
		assert p.n == 'rex'
		seen = true
	}
	assert seen
}

fn test_as_inside_match_branch() {
	a := Animal(Dog{'rex'})
	names := match a {
		Cat { (a as Cat).n }
		Dog { (a as Dog).n }
		else { '' }
	}
	assert names == 'rex'
}

fn test_as_in_short_circuit_is_not_evaluated() {
	a := Animal(Cat{1, 'tom'})
	is_dog := a is Dog
	ok := is_dog && (a as Dog).n == 'rex'
	assert !ok
}

fn test_ierror_as_concrete() {
	fail_with_my_error() or {
		e := err as MyError
		assert e.code == 7
		p := err as &MyError
		assert p.code == 7
		return
	}
	assert false
}

fn run_child(executable string, args []string) (int, string) {
	mut child := os.new_process(executable)
	child.set_args(args)
	child.set_redirect_stdio_merged()
	child.run()
	output := child.stdout_slurp()
	child.wait()
	code := child.code
	child.close()
	return code, output
}

// Build the cast probes together and run each panic in its own process.
fn test_failed_interface_casts_panic() {
	dir := os.join_path(os.vtmp_dir(), 'interface_cast_probes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	program := os.join_path(dir, 'program' + $if windows { '.exe' } $else { '' })
	os.write_file(source, '
interface Animal {
	name() string
}

struct Dog {
	n string
}

fn (d Dog) name() string {
	return d.n
}

struct Cat {
	lives int
}

fn (c Cat) name() string {
	return "cat"
}

struct MyError {
	Error
}

struct OtherError {
	Error
}

fn fail_concrete() ! {
	return OtherError{}
}

fn check_concrete_cast(mode string) {
	a := Animal(Dog{"rex"})
	match mode {
		"value" {
			c := a as Cat
			println(c.lives)
		}
		"pointer" {
			c := a as &Cat
			println(c.lives)
		}
		"concrete_error" {
			fail_concrete() or {
				e := err as MyError
				println(e.msg())
			}
		}
		else {
			println((a as Dog).n)
		}
	}
}

interface Namer {
	name() string
}

interface Empty {}

enum Color {
	red
}

fn (c Color) name() string {
	return "color"
}

struct EnumDog {}

fn (d EnumDog) name() string {
	return "dog"
}

fn check_enum_cast(mode string) {
	match mode {
		"enum" {
			d := Namer(Color.red) as EnumDog
			println(d)
		}
		"fixed" {
			c := Empty([1, 2]!) as Color
			println(c)
		}
		else {}
	}
}

interface Named {
	name() string
}

interface Sized {
	size() int
}

interface Tagged {
	tag() string
}

interface Counted {
	count int
}

struct Plain {}

fn (p Plain) name() string {
	return "plain"
}

struct Box {}

fn (b Box) name() string {
	return "box"
}

fn (b Box) size() int {
	return 5
}

struct Label {
	count int
}

fn (l Label) tag() string {
	return "label"
}

fn fail_interface() ! {
	return error("plain")
}

fn check_interface_cast(mode string) {
	x := Named(Plain{})
	match mode {
		"sized" {
			s := x as Sized
			println(s.size())
		}
		"tagged" {
			t := x as Tagged
			println(t.tag())
		}
		"counted" {
			c := x as Counted
			println(c.count)
		}
		"interface_error" {
			fail_interface() or {
				t := err as Tagged
				println(t.tag())
			}
		}
		else {
			println("\${x is Sized} \${x is Tagged} \${x is Counted}")
			println("\${Named(Box{}) is Sized} \${Named(Box{}) is Tagged}")
		}
	}
}

fn main() {
	mode := arguments()[1]
	match mode {
		"value", "pointer", "concrete_error", "ok" { check_concrete_cast(mode) }
		"enum", "fixed" { check_enum_cast(mode) }
		"sized", "tagged", "counted", "interface_error", "is" { check_interface_cast(mode) }
		else { panic("unknown interface cast probe") }
	}
}
')!
	mut flags := []string{}
	$if linux {
		job := os.getenv('GITHUB_JOB')
		msan_job := job == 'sanitize-memory-clang'
		asan_job := job == 'sanitize-address-clang-without-gc'
		if msan_job || asan_job {
			flags << ['-gc', 'none']
			// The panic probes check the message and exit status.
			flags << ['-d', 'no_backtrace']
			test_glibc := $if glibc ? { true } $else { false }
			if msan_job || test_glibc {
				// Keep the inferred define order to share the module cache.
				flags << '-glibc'
			}
		}
	}
	code, output := run_child(@VEXE, [...flags, '-o', program, source])
	assert code == 0, output
	ok_code, ok_output := run_child(program, ['ok'])
	assert ok_code == 0, ok_output
	assert ok_output.trim_space() == 'rex'
	is_code, is_output := run_child(program, ['is'])
	assert is_code == 0, is_output
	assert is_output.trim_space() == 'false false false\ntrue false'
	for mode, message in {
		'value':           'as cast: cannot cast `main.Dog` to `main.Cat`'
		'pointer':         'as cast: cannot cast `main.Dog` to `main.Cat`'
		'concrete_error':  'as cast: cannot cast `main.OtherError` to `main.MyError`'
		'enum':            'as cast: cannot cast `main.Color` to `main.EnumDog`'
		'fixed':           'as cast: cannot cast `[2]int` to `main.Color`'
		'sized':           'as cast: cannot cast `main.Plain` to `main.Sized`'
		'tagged':          'as cast: cannot cast `main.Plain` to `main.Tagged`'
		'counted':         'as cast: cannot cast `main.Plain` to `main.Counted`'
		'interface_error': 'as cast: cannot cast `MessageError` to `main.Tagged`'
	} {
		exit_code, panic_output := run_child(program, [mode])
		assert exit_code != 0, '${mode}: ${panic_output}'
		assert panic_output.contains(message), '${mode}: ${panic_output}'
	}
}

// Test for bug #17372: Uninitialized interface type field gives runtime error when accessing it
// Expected behavior: print "nil" instead of causing a runtime crash

interface Boo {}

struct Foo {
	boo Boo
}

@[noinit]
struct Bar {
	boo Boo
}

fn test_uninitialized_interface_field_str() {
	// Printing uninitialized interface field should return "nil", not crash
	s := '${Foo{}.boo}'
	assert s == 'nil', 'Expected "nil" for uninitialized interface, got "${s}"'
}

fn test_uninitialized_interface_field_in_struct_str() {
	// Struct containing uninitialized interface should also work
	foo := Foo{}
	s := '${foo}'
	assert s.contains('boo: nil'), 'Expected struct str to contain "boo: nil", got "${s}"'
}

fn test_noinit_struct_with_interface_field() {
	bar := Bar{}
	s := '${bar.boo}'
	assert s == 'nil', 'Expected "nil" for noinit struct interface field, got "${s}"'
}
