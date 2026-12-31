module types

import v.parser
import v.pref

fn check_label_source(source string, parallel bool) []TypeError {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('labels.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics_opt(parallel)
	return tc.errors
}

fn test_duplicate_labels_with_no_goto() {
	for parallel in [false, true] {
		for source in [
			'fn main() {\nouter: for { break outer }\nouter: for { break outer }\n}',
			'fn main() {\nouter: for { break outer }\nif true {\nouter: for { break outer }\n}\n}',
			'outer: for { break outer }\nouter: for { break outer }\n',
		] {
			errors := check_label_source(source, parallel)
			assert errors.len == 1, '${source}\n${errors}'
			assert errors[0].msg == 'label `outer` is already defined', errors.str()
		}
	}
}

fn test_labels_are_local_to_each_function() {
	source := 'fn other() {\nouter: for { break outer }\n}
fn main() {
	outer: for { break outer }
	f := fn () {
		outer: for { break outer }
	}
	f()
	other()
}'
	for parallel in [false, true] {
		errors := check_label_source(source, parallel)
		assert errors.len == 0, errors.str()
	}
}

fn test_labels_in_mutually_exclusive_comptime_branches() {
	source := 'fn run[T]() {
	\$if T is int {
		outer: for { break outer }
	} \$else {
		outer: for { break outer }
	}
}
fn main() {
	run[int]()
	run[string]()
}'
	errors := check_label_source(source, false)
	assert errors.len == 0, errors.str()
}

fn test_conditional_label_still_conflicts_with_later_label() {
	source := 'fn run[T]() {
	\$if T is int {
		first: for { break first }
	} \$else {
		second: for { break second }
	}
	second: for { break second }
}
fn main() {
	run[string]()
}'
	errors := check_label_source(source, false)
	assert errors.any(it.msg == 'label `second` is already defined'), errors.str()
}
