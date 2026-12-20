struct RuntimeBranchApp {}

fn (app &RuntimeBranchApp) tags() []int {
	return [1]
}

fn (app &RuntimeBranchApp) handler(x int) int {
	return x
}

fn collect_reflected[A](app &A, wanted string) []int {
	mut out := []int{}
	$for method in A.methods {
		if method.name == wanted {
			out << app.$method()
		}
	}
	return out
}

fn test_incompatible_method_specialization_is_skipped() {
	assert collect_reflected(&RuntimeBranchApp{}, 'tags') == [1]
	// `handler` takes an argument, so `app.$method()` cannot be specialized for
	// it. The runtime branch must contribute nothing instead of appending the
	// zero value of a dropped operand.
	assert collect_reflected(&RuntimeBranchApp{}, 'handler') == []
}

struct ElidedBranchApp {}

fn (app &ElidedBranchApp) tags() []int {
	return [1]
}

fn (app &ElidedBranchApp) other() []int {
	return [2]
}

fn collect_runtime_else_if[A](flag bool) []string {
	mut out := []string{}
	$for method in A.methods {
		if flag {
			out << 'flag ' + method.name
		} else if method.name == 'tags' {
			out << 'tags'
		}
	}
	return out
}

fn collect_comptime_else_if[A]() []string {
	mut out := []string{}
	$for method in A.methods {
		$if A is ElidedBranchApp {
			out << 'a ' + method.name
		} $else $if method.name == 'tags' {
			out << 'x'
		}
	}
	return out
}

fn test_elided_else_if_keeps_the_enclosing_if() {
	// The `else if method.name == ...` branch is elided for `other`; the enclosing
	// `if` must remain, including its branches that do not depend on the method.
	assert collect_runtime_else_if[ElidedBranchApp](true) == ['flag tags', 'flag other']
	assert collect_runtime_else_if[ElidedBranchApp](false) == ['tags']
	assert collect_comptime_else_if[ElidedBranchApp]() == ['a tags', 'a other']
}

struct StmtListApp {}

fn (app &StmtListApp) tags() string {
	return 'T'
}

fn (app &StmtListApp) other(x int) string {
	return 'O${x}'
}

fn collect_for_body[A]() []string {
	mut out := []string{}
	$for method in A.methods {
		for i in 0 .. 1 {
			for at in method.attrs {
				out << 'at ' + at
			}
			out << 'for ${i} ' + method.name
		}
	}
	return out
}

fn collect_match_and_for_in[A]() []string {
	mut out := []string{}
	$for method in A.methods {
		match method.name {
			'tags' {
				for at in method.attrs {
					out << 'at ' + at
				}
				out << 'match ' + method.name
			}
			else {
				out << 'else ' + method.name
			}
		}
		for x in [1] {
			for at in method.attrs {
				out << 'at ' + at
			}
			out << 'forin ${x} ' + method.name
		}
	}
	return out
}

fn collect_closure[A]() []string {
	mut out := []string{}
	$for method in A.methods {
		f := fn [method] () string {
			mut res := ''
			for at in method.attrs {
				res += 'at ' + at
			}
			return res + 'closure ' + method.name
		}
		out << f()
	}
	return out
}

fn collect_incompatible_call_in_loop[A](app &A) []string {
	mut out := []string{}
	$for method in A.methods {
		for i in 0 .. 1 {
			if method.name == 'tags' {
				out << 'call ' + app.$method()
			}
			out << 'loop ${i} ' + method.name
		}
	}
	return out
}

fn test_elided_statements_keep_the_enclosing_statement_list() {
	// Methods without attributes fold `for at in method.attrs` away. Only that
	// statement may disappear, not the loop, match or closure that holds it.
	assert collect_for_body[StmtListApp]() == ['for 0 tags', 'for 0 other']
	assert collect_match_and_for_in[StmtListApp]() == ['match tags', 'forin 1 tags', 'else other',
		'forin 1 other']
	assert collect_closure[StmtListApp]() == ['closure tags', 'closure other']
	assert collect_incompatible_call_in_loop(&StmtListApp{}) == ['call T', 'loop 0 tags', 'loop 0 other']
}
