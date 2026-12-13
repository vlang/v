enum EnumInKind {
	a
	b
	c
}

fn short_in_left(kinds []EnumInKind) bool {
	return .a in kinds
}

fn short_not_in_left(kinds []EnumInKind) bool {
	return .b !in kinds
}

fn short_in_fixed(kinds [2]EnumInKind) bool {
	return .a in kinds
}

fn test_short_enum_on_left_of_in() {
	kinds := [EnumInKind.a]
	assert short_in_left(kinds)
	assert .b in [EnumInKind.a, EnumInKind.b]
	assert .b !in kinds
	assert short_not_in_left(kinds)
	assert short_in_fixed([2]EnumInKind{init: EnumInKind.a})
	assert !short_in_left([EnumInKind.b])
	// shorthand on the right keeps working
	k := EnumInKind.a
	assert k in [.a, .b]
	assert k !in [.b, .c]
}

enum Other {
	a
	b
}

enum Kind {
	x
	y
	b
}

type KindAlias = Kind

// an enum shorthand in a const fixed array resolves against the array's
// element type, not against whichever enum in the program happens to
// have a value with that name
const fixed = [Kind.x, .b]!
const dynamic = [Kind.x, .b]
const alias_fixed = [KindAlias(Kind.x), .b]!
const other_fixed = [Other.a, .b]!

fn test_enum_shorthand_in_const_arrays() {
	assert fixed == [Kind.x, Kind.b]
	assert dynamic == [Kind.x, Kind.b]
	assert Kind.b in fixed
	assert alias_fixed == [KindAlias(Kind.x), KindAlias(Kind.b)]
	assert other_fixed == [Other.a, Other.b]
	_ = Other.a
}
