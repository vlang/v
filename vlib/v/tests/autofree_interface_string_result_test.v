import os

// With -autofree, the string that an interface method returns is freed, if every implementation
// returns a literal or a new string. The error interface IError is one of these.
const autofree_interface_string_result_source = 'import os

interface Named {
	name() string
	quoted() string
}

struct Person {
	text string
}

fn (p Person) name() string {
	return p.text
}

fn (p Person) quoted() string {
	return "\'" + p.text + "\'"
}

struct Employee {
	Person
	number int
}

struct Nobody {}

fn (n Nobody) name() string {
	return \'nobody\'
}

fn (n Nobody) quoted() string {
	return \'\'
}

interface Same {
	same(s string) string
}

struct Echo {}

// The result is the argument, so the caller of the interface method must not free it.
fn (e Echo) same(s string) string {
	return s
}

struct TextError {
	Error
	text string
}

fn (e TextError) msg() string {
	return e.text
}

fn (e TextError) code() int {
	return 7
}

struct EmptyError {
	Error
}

fn fail(kind int, n int) ! {
	match kind {
		0 { return TextError{
				text: \'t\'.repeat(n)
			} }
		1 { return error_with_code(\'c\'.repeat(n), 4) }
		else { return EmptyError{} }
	}
}

fn main() {
	n := os.args.len + 5
	people := [Named(Person{\'p\'.repeat(n)}), Named(Employee{Person{\'e\'.repeat(n)}, 1}),
		Named(Nobody{})]
	mut total := 0
	eprintln(\'BEGIN field\')
	for _ in 0 .. 3 {
		for person in people {
			name := person.name()
			total += name.len
		}
	}
	eprintln(\'END field\')
	eprintln(\'BEGIN concat\')
	for _ in 0 .. 3 {
		for person in people {
			quoted := person.quoted()
			total += quoted.len
		}
	}
	eprintln(\'END concat\')
	assert total == 3 * (2 * n + 6) + 3 * (2 * n + 4)
	text := IError(TextError{
		text: \'t\'.repeat(n)
	})
	coded := error_with_code(\'c\'.repeat(n), 4)
	eprintln(\'BEGIN message\')
	for _ in 0 .. 3 {
		a := text.msg()
		b := coded.msg()
		total += a.len + b.len
	}
	eprintln(\'END message\')
	eprintln(\'BEGIN str\')
	for _ in 0 .. 3 {
		a := text.str()
		b := coded.str()
		assert a.ends_with(\'t; code: 7\') && b.ends_with(\'c; code: 4\')
	}
	eprintln(\'END str\')
	for kind, want in [\'t\'.repeat(n), \'c\'.repeat(n), \'\'] {
		fail(kind, n) or {
			a := err.msg()
			b := err.msg()
			assert a == want && b == want
		}
	}
	assert people[0].name() == \'p\'.repeat(n) && people[1].name() == \'e\'.repeat(n)
	echo_ := Same(Echo{})
	source := \'s\'.repeat(n)
	for _ in 0 .. 3 {
		result := echo_.same(source)
		assert result == source
	}
	assert source == \'s\'.repeat(n)
	println(\'ok\')
}
'

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interface_string_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_string_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_string_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field', 'concat', 'message', 'str'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
