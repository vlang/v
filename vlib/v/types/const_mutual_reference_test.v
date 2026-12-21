module types

import os
import v.parser
import v.pref

fn const_cycle_errors(source string) []string {
	path := os.join_path(os.vtmp_dir(), 'v_const_mutual_reference_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	return tc.errors.filter(it.msg.starts_with('cycle in constant')).map(it.msg)
}

fn test_mutual_const_reference_is_reported_as_a_cycle() {
	for source in [
		'const a = b + 1\nconst b = a + 1\n\nfn main() {\n\tprintln(a)\n}\n',
		'const a = b\nconst b = a\n\nfn main() {\n\tprintln(a)\n}\n',
	] {
		errors := const_cycle_errors(source)
		assert 'cycle in constant `a`' in errors, errors.str()
		assert 'cycle in constant `b`' in errors, errors.str()
	}
}

fn test_longer_mutual_const_reference_chain_is_reported() {
	errors := const_cycle_errors('const a = b\nconst b = c\nconst c = a\n\nfn main() {\n\tprintln(a)\n}\n')
	assert errors.len == 3, errors.str()
}

fn test_fn_literal_param_in_other_const_is_not_a_cycle() {
	for source in [
		'const b = [1, 2].map(fn (a int) int {\n\treturn a * 2\n})\nconst a = b.len\n\nfn main() {\n\tprintln(a)\n}\n',
		'const b = fn (a int) int {\n\treturn a\n}\nconst a = b(1)\n\nfn main() {\n\tprintln(a)\n}\n',
	] {
		errors := const_cycle_errors(source)
		assert errors.len == 0, errors.str()
	}
}

// Every constant uses the previous one twice. A walk that revisits shared
// constants once per path takes 2^22 steps here; one shared visited set keeps it
// linear. (Longer chains hit an unrelated exponential cost elsewhere.)
fn test_shared_const_reuse_is_not_a_cycle() {
	mut source := 'const c0 = 1\n'
	for i in 1 .. 23 {
		source += 'const c${i} = c${i - 1} + c${i - 1}\n'
	}
	source += '\nfn main() {\n\tprintln(c22)\n}\n'
	errors := const_cycle_errors(source)
	assert errors.len == 0, errors.str()
}
