// vtest ownership
import os

const retained_values_root = os.join_path(os.vtmp_dir(), 'retained_values_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(retained_values_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(retained_values_root) or {}
}

// Build on the first use of each mode and run each case in its own process.
fn run_retained_values(mode string, args []string) os.Result {
	root := os.join_path(retained_values_root, mode)
	bin := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	if os.is_file(bin) {
		return os.exec([bin, ...args])
	}
	os.mkdir_all(root) or { panic(err) }
	source := os.join_path(root, 'main.v')
	// #32453. Strict ownership transfers a by-value argument, so repeated strict
	// calls explicitly borrow it. Autofree preserves the source for both calls.
	program := if mode == '-ownership' {
		retained_values_program.replace_once('has_value(e Expr)', 'has_value(e &Expr)')
	} else {
		retained_values_program
	}
	os.write_file(source, program) or { panic(err) }
	return os.exec([@VEXE, '-gc', 'none', mode, '-o', bin, 'run', source, ...args])
}

fn check_retained_values(name string, expected string) {
	// The field copy fixture uses os.args.len to construct its input.
	args := if name == 'copy' { []string{} } else { [name] }
	autofree := spawn run_retained_values('-autofree', args)
	ownership := run_retained_values('-ownership', args)
	results := [autofree.wait(), ownership]
	for i, mode in ['-autofree', '-ownership'] {
		result := results[i]
		assert result.exit_code == 0, '${name} ${mode}: ${result.output}'
		assert result.output.trim_space().replace('\r\n', '\n') == expected, '${name} ${mode}: ${result.output}'
	}
}

const retained_values_program = r"
import io
import os

struct Value {
	text string
}

struct Test {
	value ?Value
}

struct Expr {
	factor Test
}

fn has_value(e Expr) bool {
	test := e.factor
	mut other := Test{value: Value{'old'.repeat(2)}}
	assert other.value != none
	other = (e.factor)
	return test.value != none && other.value != none
}

fn check_copy() {
	e := Expr{
		factor: Test{
			value: Value{'hello'.repeat(os.args.len + 1)}
		}
	}
	assert has_value(e)
	assert has_value(e)
	v := e.factor.value or { Value{} }
	assert v.text == 'hellohello'
}

// #32452
struct Conn {
mut:
	last_err IError = none
	warnings []IError
}

fn (mut c Conn) run() ! {
	if c.last_err !is none {
		return c.last_err
	}
}

struct Warning {
	text string
}

fn (w Warning) msg() string {
	return w.text
}

fn (w Warning) code() int {
	return 7
}

fn check_errors() {
	mut c := Conn{}
	c.warnings << error('careful')
	c.warnings << Warning{'abc'.repeat(2)}
	c.last_err = io.NotExpected{}
	c.run() or { assert err is io.NotExpected }
	for _ in 0 .. 2 {
		saved := c.warnings.clone()
		assert saved.len == 2
		assert saved[0].msg() == 'careful'
		assert saved[1].msg() == 'abcabc'
		assert saved[1].code() == 7
	}
	assert c.warnings[1].msg() == 'abcabc'
}

interface Drop {
mut:
	drop()
}

struct Counted implements Drop {
	id int
}

fn (w &Counted) msg() string {
	return 'tracked'
}

fn (w &Counted) code() int {
	return w.id
}

fn (w &Counted) clone() Counted {
	return Counted{w.id + 1}
}

fn (mut w Counted) drop() {
	println(w.id)
}

fn (mut w Counted) free() {
	println(w.id)
}

fn check_counted() {
	mut errors := []IError{}
	errors << Counted{10}
	saved := errors.clone()
	assert saved[0].code() == 11
	assert errors[0].code() == 10
}

// #32454
struct Token implements Drop {
	label string
}

fn (mut t Token) drop() {
	println(t.label)
}

fn (mut t Token) free() {
	println(t.label)
}

struct Select {
	text string
}

struct Insert {
	query ?Select
}

struct Delete {}

type Stmt = Delete | Insert | Select

fn plan(fail bool) ! {
	if fail {
		return error('failed')
	}
}

fn resolve(stmt Stmt, fail bool) ! {
	match stmt {
		Delete, Select {
			outer := Token{'outer'}
			if outer.label.len > 0 {
				inner := Token{'inner'}
				assert inner.label.len == 5
				plan(fail)!
			}
		}
		Insert {
			if query := stmt.query {
				other := Token{'other'}
				assert other.label != query.text
				plan(fail)!
			}
		}
	}
}

fn check_match() ! {
	resolve(Delete{}, false)!
	resolve(Select{'one'}, false)!
	resolve(Delete{}, true) or { println(err.msg()) }
	resolve(Select{'two'}, true) or { println(err.msg()) }
	resolve(Insert{Select{'three'}}, false)!
}

fn main() {
	if os.args.len == 1 {
		check_copy()
		return
	}
	match os.args[1] {
		'errors' { check_errors() }
		'counted' { check_counted() }
		'match' { check_match()! }
		else { panic('unknown retained value case') }
	}
}
"

fn test_retained_parameter_field_copy() {
	check_retained_values('copy', '')
}

fn test_stored_error_projection_and_array_clone() {
	check_retained_values('errors', '')
}

fn test_cloned_and_original_error_cleanup() {
	check_retained_values('counted', '11\n10')
}

fn test_multi_type_match_cleanup_stays_in_its_branch() {
	expected := 'inner\nouter\ninner\nouter\ninner\nouter\nfailed\ninner\nouter\nfailed\nother'
	check_retained_values('match', expected)
}
