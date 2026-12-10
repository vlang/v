import os

const returned_field_clone_types = 'struct Inner {
	s string
}

struct Val {
	s string
	inner Inner
}
'

const returned_field_clone_callers = 'fn call_before(v Val) int {
	t := v.text()
	return t.len
}

fn call_nested(v &Val) int {
	t := v.nested_text()
	return t.len
}

fn call_borrowed(v Val) int {
	t := v.borrowed()
	return t.len
}

fn call_literal(v Val) int {
	t := v.literal()
	return t.len
}
'

const returned_field_clone_methods = 'fn (v Val) text() string {
	return v.s.clone()
}

fn (v &Val) nested_text() string {
	return v.inner.s.clone()
}

fn (v Val) borrowed() string {
	return v.s
}

fn (v Val) literal() string {
	return "constant"
}
'

const returned_field_clone_main = 'fn call_after(v Val) int {
	t := v.text()
	return t.len
}

fn main() {
	v := Val{
		s: "abc".repeat(2)
		inner: Inner{"xyz".repeat(2)}
	}
	eprintln("BEGIN before")
	assert call_before(v) == 6
	eprintln("END before")
	eprintln("BEGIN after")
	assert call_after(v) == 6
	eprintln("END after")
	eprintln("BEGIN nested")
	assert call_nested(&v) == 6
	eprintln("END nested")
	eprintln("BEGIN borrowed")
	assert call_borrowed(v) == 6
	eprintln("END borrowed")
	eprintln("BEGIN literal")
	assert call_literal(v) == 8
	eprintln("END literal")
	assert v.s == "abcabc"
	assert v.inner.s == "xyzxyz"
}
'

fn test_autofree_returned_field_clone_ignores_declaration_order() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_field_clone_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for split_files in [false, true] {
		source := os.join_path(root, 'main.v')
		methods := os.join_path(root, 'z_methods.v')
		if split_files {
			os.write_file(source, returned_field_clone_types + returned_field_clone_callers +
				returned_field_clone_main)!
			os.write_file(methods, returned_field_clone_methods)!
		} else {
			os.write_file(source, returned_field_clone_types + returned_field_clone_callers +
				returned_field_clone_methods + returned_field_clone_main)!
		}
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
				'-gc', 'none', '-d', 'trace_free', ...mode, 'run', root])
			assert out.exit_code == 0, '${split_files} ${mode}: ${out.output}'
			for region, expected in {
				'before':   1
				'after':    1
				'nested':   1
				'borrowed': 0
				'literal':  0
			} {
				trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
				assert trace.count('free ptr:') == expected, '${split_files} ${mode} ${region}: ${out.output}'
			}
		}
	}
}
