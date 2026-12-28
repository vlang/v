module types

import v.parser
import v.pref

const must_use_type_header = '@[must_use]
struct Guard {
	ok bool
}

fn make_guard() Guard {
	return Guard{ok: true}
}

fn (g Guard) arm() Guard {
	return g
}

fn (g Guard) check() bool {
	return g.ok
}

fn use_guard(g Guard) bool {
	return g.ok
}
'

fn must_use_type_diagnostics(source string, ownership_mode bool) ([]TypeError, []TypeError) {
	path := 'must_use_type.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	if ownership_mode {
		// The ownership state is allocated only by ownership-enabled compilers;
		// setting it exercises the strict diagnostic gate in ordinary builds.
		tc.ownership = &OwnershipState{}
	}
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return tc.errors.clone(), tc.notices.clone()
}

fn test_must_use_type_warns_by_default_and_errors_in_ownership_mode() {
	discarded := must_use_type_header + 'fn main() {
	make_guard()
	g := make_guard()
	g.arm()
	Guard{}
}
'
	errors, notices := must_use_type_diagnostics(discarded, false)
	assert errors.len == 0, errors.str()
	expected := 'return value must be used, type `Guard` was tagged with `@[must_use]`'
	assert notices.filter(it.msg == expected).len == 3, notices.str()

	own_errors, own_notices := must_use_type_diagnostics(discarded, true)
	assert own_errors.filter(it.msg == expected).len == 3, own_errors.str()
	assert own_notices.filter(it.msg == expected).len == 0, own_notices.str()
}

fn test_must_use_type_ignores_used_values_and_void_expressions() {
	used := must_use_type_header + 'fn get_guard() Guard {
	return make_guard()
}

fn main() {
	_ = make_guard()
	_ := make_guard()
	mut g := make_guard()
	g = make_guard()
	println(use_guard(make_guard()))
	if make_guard().check() {
		println(g.ok)
	}
	match make_guard().check() {
		true { println("yes") }
		else { println("no") }
	}
	defer {
		println("done")
	}
	_ = get_guard()
	println("")
}
'
	for ownership_mode in [false, true] {
		errors, notices := must_use_type_diagnostics(used, ownership_mode)
		assert errors.len == 0, errors.str()
		assert !notices.any(it.msg.contains('`@[must_use]`')), notices.str()
	}
}
