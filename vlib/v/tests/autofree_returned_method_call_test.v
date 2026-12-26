module main

import os

const source = r'struct Name {
	text string
}

fn (n Name) str() string {
	return "<${n.text}>"
}

fn (n Name) sql(params map[string]string) string {
	return n.str()
}

struct Negated {
	sign string
	name &Name
}

fn (n Negated) sql(params map[string]string) string {
	return n.sign + n.name.sql(params)
}

type Primary = Name | Negated

fn (p Primary) sql(params map[string]string) string {
	return match p {
		Name, Negated { p.sql(params) }
	}
}

struct Test {
	primary Primary
}

fn (t Test) sql(params map[string]string) string {
	text := t.primary.sql(params)
	upper := text.to_upper()
	return "NOT ${upper}"
}

struct Kept {
	text string
}

// Returns the string of its receiver, which the caller must not free.
fn (k Kept) sql() string {
	return k.text
}

struct Fresh {
	text string
}

fn (f Fresh) sql() string {
	return "<${f.text}>"
}

// The two variables with the name e have different types.
fn same_name(fresh []Fresh, kept []Kept) string {
	for e in fresh {
		if e.text == "none" {
			return e.sql()
		}
	}
	for e in kept {
		return e.sql()
	}
	return "x"
}

fn use_name(test Test, params map[string]string) int {
	text := test.sql(params)
	return text.len
}

fn use_same_name(fresh []Fresh, kept []Kept) int {
	text := same_name(fresh, kept)
	return text.len
}

fn main() {
	n := arguments().len
	name := Name{"name${n}"}
	params := map[string]string{}
	test := Test{
		primary: Negated{"-", &name}
	}
	fresh := [Fresh{"fresh${n}"}]
	kept := [Kept{"kept${n}"}]
	eprintln("BEGIN")
	mut total := 0
	for _ in 0 .. 5 {
		total += use_name(test, params)
	}
	eprintln("END")
	for _ in 0 .. 5 {
		total += use_same_name(fresh, kept)
	}
	println("${total} ${kept[0].text}")
}
'

// The result of a method that only returns the result of another method of its receiver is a new
// string too, also when the method is called through a sum type.
fn test_result_of_a_method_that_returns_a_method_call_is_freed() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_returned_method_call_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	program := os.join_path(dir, 'main.v')
	os.write_file(program, source)!
	for jobs in ['1', '4'] {
		binary := os.join_path(dir, 'main_${jobs}')
		os.setenv('VJOBS', jobs, true)
		flags := '-nocache -autofree -gc none -d trace_free -d trace_malloc'
		built := os.execute('${os.quoted_path(@VEXE)} ${flags} -o ${os.quoted_path(binary)} ${os.quoted_path(program)}')
		assert built.exit_code == 0, built.output
		run := os.execute(os.quoted_path(binary))
		assert run.exit_code == 0, run.output
		assert run.output.contains('85 kept1'), run.output
		mut allocated := 0
		mut freed := 0
		for line in run.output.all_after('BEGIN').all_before('END').split_into_lines() {
			if line.starts_with('_v_malloc') || line.starts_with('malloc_noscan') {
				allocated++
			} else if line.contains('free ptr:') {
				freed++
			}
		}
		assert allocated > 0, run.output
		assert freed == allocated, 'VJOBS=${jobs}: ${freed} of ${allocated} freed'
	}
}
