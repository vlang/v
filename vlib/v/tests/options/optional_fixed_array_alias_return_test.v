// vtest vflags: -autofree
type AliasInts = []int

fn fixed_pair(present bool) ?[2]int {
	if present {
		return [1, 2]!
	}
	return none
}

fn alias_pair(present bool) ?AliasInts {
	return fixed_pair(present)
}

fn alias_pair_local(present bool) ?AliasInts {
	pair := fixed_pair(present)
	return pair
}

fn test_optional_fixed_array_alias_return() {
	assert (alias_pair(true) or { panic('missing pair') }) == AliasInts([1, 2])
	assert alias_pair(false) == none
	assert (alias_pair_local(true) or { panic('missing pair') }) == AliasInts([1, 2])
	assert alias_pair_local(false) == none
}
