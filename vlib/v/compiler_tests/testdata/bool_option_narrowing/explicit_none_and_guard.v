// H SPEC 3.3: explicit `== none`, `if guard`, and `?` propagation keep the
// distinction between absent, present false, and present true.

fn explicit_none(x ?bool) string {
	if x == none {
		return 'none'
	}
	if x == none {
		return 'duplicate-none'
	}
	if x {
		return 'true'
	}
	return 'false'
}

fn guard_value(x ?bool) string {
	if v := x {
		if v {
			return 'true'
		}
		return 'false'
	}
	return 'none'
}

fn propagate(x ?bool) ?string {
	if x? {
		return 'true'
	}
	return 'false'
}

fn chain(x ?bool) string {
	if x == none {
		return 'none'
	} else if x {
		return 'true'
	} else {
		return 'false'
	}
}

fn main() {
	assert explicit_none(none) == 'none'
	assert explicit_none(false) == 'false'
	assert explicit_none(true) == 'true'

	absent := ?bool(none)
	present_false := ?bool(false)
	present_true := ?bool(true)
	assert absent == none
	assert none == absent
	assert !(absent != none)
	assert !(none != absent)
	assert present_false != none
	assert none != present_false
	assert !(present_false == none)
	assert present_true != none
	assert none != present_true
	assert !(present_true == none)

	assert guard_value(none) == 'none'
	assert guard_value(false) == 'false'
	assert guard_value(true) == 'true'

	assert (propagate(none) or { 'propagated' }) == 'propagated'
	assert propagate(false)? == 'false'
	assert propagate(true)? == 'true'

	assert chain(none) == 'none'
	assert chain(false) == 'false'
	assert chain(true) == 'true'
	println('ok')
}
