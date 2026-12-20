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
