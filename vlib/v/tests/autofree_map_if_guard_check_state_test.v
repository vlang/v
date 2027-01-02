// vtest vflags: -autofree
// Lowering checks the body of a `map()` again. The scopes and smartcasts of that check lived in
// an arena that was released between two stages, so the compiler crashed on the next such body.
fn guard_opt(x int) ?string {
	if x > 1 {
		return 'o${x}'
	}
	return none
}

fn guarded(xs []int) []string {
	return xs.map(if v := guard_opt(it) { [v].map(it + v) } else { ['k'].map(it + '-') }).map(it.join('+'))
}

fn nested_guards(xs []int) []string {
	return xs.map(if v := guard_opt(it) {
		if z := guard_opt(it + 1) { [v, z].map(it + z) } else { [v].map(it + v) }
	} else {
		['k'].map(it)
	}).map(it.join('+'))
}

fn generic_guarded[T](xs []T) []string {
	return xs.map(if v := guard_opt(it) { [v, 'g'].map(it + v) } else { ['k'].map(it + '-') }).map(it.join('+'))
}

fn test_map_bodies_with_if_guards() {
	assert guarded([1, 2]) == ['k-', 'o2o2']
	assert nested_guards([1, 2]) == ['k', 'o2o3+o3o3']
	// A generic body is lowered in a later stage than the others.
	assert generic_guarded([1, 2]) == ['k-', 'o2o2+go2']
	in_literal := fn (xs []int) []string {
		return xs.map(if v := guard_opt(it) { [v].map(it + v) } else { ['k'].map(it + '-') }).map(it.join('+'))
	}
	assert in_literal([1, 2]) == ['k-', 'o2o2']
}
