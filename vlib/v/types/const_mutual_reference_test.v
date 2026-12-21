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

// Long chains of constants must not be walked once per constant: that was
// quadratic (3000 constants took ~18 s to check). Backward chains are shorter
// here, since forward const references are slow to check elsewhere.
fn test_long_const_chain_is_not_a_cycle() {
	mut forward := 'const c0 = 1\n'
	for i in 1 .. 3000 {
		forward += 'const c${i} = c${i - 1} + 1\n'
	}
	mut backward := 'const c0 = 1\n'
	for i in 1 .. 300 {
		backward = 'const c${i} = c${i - 1} + 1\n' + backward
	}
	for source in [forward, backward] {
		errors := const_cycle_errors(source + '\nfn main() {\n\tprintln(c1)\n}\n')
		assert errors.len == 0, errors.str()
	}
}

// Constants that only lead into a cycle are not part of it; the constants of
// the cycle are still reported, even after the chain was found to be acyclic.
fn test_cycle_after_const_chain_is_reported() {
	mut source := 'const c0 = 1\n'
	for i in 1 .. 50 {
		source += 'const c${i} = c${i - 1} + 1\n'
	}
	source += 'const a = c49 + b\nconst b = a + c10\nconst d = a\n\nfn main() {\n\tprintln(d)\n}\n'
	errors := const_cycle_errors(source)
	assert errors.len == 2, errors.str()
	assert 'cycle in constant `a`' in errors, errors.str()
	assert 'cycle in constant `b`' in errors, errors.str()
}
