import os

const paren_type_root = os.join_path(os.vtmp_dir(), 'v_paren_type_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(paren_type_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(paren_type_root) or {}
}

const paren_type_source = "import os

fn give_option() ?([]u64) {
	return [u64(1), 2]
}

fn give_result() !([]string) {
	return ['a', 'b', 'c']
}

fn give_plain() (int) {
	return 7
}

fn give_multi() (int, string) {
	return 2, 'two'
}

fn main() {
	match os.args[1] {
		'option_array' {
			xs := give_option() or { return }
			println(int_str(xs.len))
			println(u64__str(xs[0]))
		}
		'result_array' {
			xs := give_result() or { return }
			println(int_str(xs.len))
			println(xs[2])
		}
		'plain' {
			println(int_str(give_plain() + 1))
		}
		'multi' {
			n, s := give_multi()
			println(int_str(n))
			println(s)
		}
		else { panic('unknown return type case') }
	}
}
"

// Compile on first use and run each case in a separate process.
fn run_paren_type_case(name string) !string {
	bin := os.join_path(paren_type_root, 'program' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		src := os.join_path(paren_type_root, 'main.v')
		os.write_file(src, paren_type_source)!
		compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// A single type in parentheses is a grouped type, not a one-element
// multi-return. Keeping the parentheses in the type text made the checker look
// for a type literally named `([]u64)`, so the option unwrapped to something
// with neither `len` nor an index.
fn test_option_returning_parenthesized_array_is_the_array_type() {
	out := run_paren_type_case('option_array')!
	assert out == '2\n1', out
}

fn test_result_returning_parenthesized_array_is_the_array_type() {
	out := run_paren_type_case('result_array')!
	assert out == '3\nc', out
}

fn test_parenthesized_plain_return_type_is_unwrapped() {
	out := run_paren_type_case('plain')!
	assert out == '8', out
}

// The parentheses still mean a multi-return when there is more than one type.
fn test_multi_return_still_works() {
	out := run_paren_type_case('multi')!
	assert out == '2\ntwo', out
}
