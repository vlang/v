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
