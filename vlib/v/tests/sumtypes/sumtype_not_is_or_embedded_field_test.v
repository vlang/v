struct Flat {
	value &Choice
}

struct Data {
	value &Choice
}

type Ref = &Data

struct Wrapped {
	Ref
}

struct Other {
	x int
}

type Choice = Flat | Wrapped | Other

fn matches(choice Choice) bool {
	// On the right of ||, value belongs to the embedded Ref in Wrapped.
	if choice !is Wrapped || choice.value !is Other {
		return false
	}
	return true
}

fn matches_chain(choice Choice, skip bool) bool {
	if choice !is Wrapped || skip || choice.value !is Other {
		return false
	}
	return true
}

fn checks_sum_address(choice Choice) bool {
	address := voidptr(&choice)
	// The address still names the tagged sum, even on the narrowed path.
	if choice !is Wrapped || voidptr(&choice) != address {
		return false
	}
	return true
}

fn test_not_is_or_smartcasts_embedded_field() {
	leaf := Choice(Other{42})
	wrapped := Choice(Wrapped{Ref(&Data{ value: &leaf })})
	assert matches(wrapped)
	assert !matches(Wrapped{Ref(&Data{ value: &wrapped })})
	assert !matches(leaf)
	assert matches_chain(wrapped, false)
	assert !matches_chain(wrapped, true)
	assert !matches_chain(leaf, false)
	assert checks_sum_address(wrapped)
	assert !checks_sum_address(leaf)
}
