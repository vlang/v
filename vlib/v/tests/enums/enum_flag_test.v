@[flag]
enum Foo {
	a
	b
	c
}

const flag_a = Foo.a

const ab = Foo.a | Foo.b

const ab2 = Foo.a | .b

const abc = Foo.a | Foo.b | Foo.c

const abc2 = Foo.a | .b | .c

const abc3 = Foo.a ^ .b

const abc4 = ~Foo.a

fn test_enum_flag_constants() {
	assert dump(flag_a) == Foo.a
	assert dump(ab) == Foo.a | Foo.b
	assert dump(ab2) == Foo.a | .b
	assert dump(abc) == Foo.a | Foo.b | Foo.c
	assert dump(abc2) == Foo.a | .b | .c
	assert dump(abc3) == Foo.a ^ .b
	assert dump(abc4) == ~Foo.a
}

fn test_enum_flag_alias_op() {
	enum_container := EnumContainer{
		et: .a | .b // works
	}

	alias_container := AliasContainer{
		at: .a | .b // fails
	}

	assert enum_container.et == .a | .b
	assert alias_container.at == .a | .b
}

@[flag]
enum EnumType {
	a
	b
	c
}

struct EnumContainer {
	et EnumType
}

type AliasType = EnumType

struct AliasContainer {
	at AliasType
}

@[flag]
enum FlagEnumCompoundAssign {
	a
	b
	c
}

type FlagEnumCompoundAssignAlias = FlagEnumCompoundAssign

fn test_flag_enum_compound_assign_with_short_enum_values() {
	mut flag := FlagEnumCompoundAssign.a
	flag |= .b
	assert flag == .a | .b
	flag ^= .a
	assert flag == .b
	flag &= .b
	assert flag == .b
}

fn test_flag_enum_alias_compound_assign_with_short_enum_values() {
	mut flag := FlagEnumCompoundAssignAlias(FlagEnumCompoundAssign.a)
	flag |= .c
	assert flag == .a | .c
	flag ^= .a
	assert flag == .c
	flag &= .c
	assert flag == .c
}

@[flag]
pub enum Flag as u8 {
	flag0
	flag1
	flag2
	flag3
	flag4
	flag5
	flag6
	flag7
}

fn test_flag_from_valid_bits() {
	a := Flag.from(0b10101110) or { panic(err) }
	assert a == Flag.flag1 | .flag2 | .flag3 | .flag5 | .flag7
}

fn test_flag_from_out_of_range_bits() {
	a := Flag.from(0b110101110) or { Flag(Flag.flag0) }
	assert a == Flag.flag0
}

struct FlagFromCounter {
mut:
	calls int
}

fn (mut counter FlagFromCounter) next() int {
	counter.calls++
	return 0b110
}

fn test_from_evaluates_argument_once() {
	mut counter := FlagFromCounter{}
	a := Flag.from(counter.next()) or { panic(err) }
	assert counter.calls == 1
	assert a == Flag.flag1 | .flag2
}
