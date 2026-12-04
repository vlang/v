enum CharacterGroup {
	chars
	alphanumerics
	numeric
	special
}

type AnotherCharGroup = CharacterGroup

fn (self CharacterGroup) value() string {
	return match self {
		.chars { 'first' }
		.alphanumerics { 'second' }
		.numeric { 'third' }
		.special { 'fourth' }
	}
}

fn CharacterGroup.values() []CharacterGroup {
	mut res := []CharacterGroup{}
	$for item in CharacterGroup.values {
		res << CharacterGroup(item.value)
	}
	return res
}

fn do_generic[T](t T) []EnumData {
	mut vals := []EnumData{}
	$for value in T.values {
		vals << value
	}
	return vals
}

fn test_main() {
	values := CharacterGroup.values()
	println('Char group values: ${values}')
	println('For loop over the values')
	for entry in CharacterGroup.values() {
		println('Value: ${entry}  ${entry.value()}')
	}

	assert values == [CharacterGroup.chars, CharacterGroup.alphanumerics, CharacterGroup.numeric,
		CharacterGroup.special]
}

fn test_alias_enum() {
	mut values := []EnumData{}
	$for entry in AnotherCharGroup.values {
		values << entry
	}
	assert values[0].value == int(CharacterGroup.chars)
	assert values[0].name == CharacterGroup.chars.str()

	assert values[1].value == int(CharacterGroup.alphanumerics)
	assert values[1].name == CharacterGroup.alphanumerics.str()

	assert values[2].value == int(CharacterGroup.numeric)
	assert values[2].name == CharacterGroup.numeric.str()

	assert values[3].value == int(CharacterGroup.special)
	assert values[3].name == CharacterGroup.special.str()
}

fn test_generic_alias_enum() {
	values := do_generic(AnotherCharGroup.chars)

	assert values[0].value == int(CharacterGroup.chars)
	assert values[0].name == CharacterGroup.chars.str()

	assert values[1].value == int(CharacterGroup.alphanumerics)
	assert values[1].name == CharacterGroup.alphanumerics.str()

	assert values[2].value == int(CharacterGroup.numeric)
	assert values[2].name == CharacterGroup.numeric.str()

	assert values[3].value == int(CharacterGroup.special)
	assert values[3].name == CharacterGroup.special.str()
}

enum Test {
	foo
	bar
}

fn test_print_value_name() {
	$for value in Test.values {
		println(value.name)
	}
}

fn test_print_value_value() {
	$for value in Test.values {
		println(value.value)
	}
}

fn test_print_both() {
	$for values in Test.values {
		println(values.name)
		println(values.value)
	}
}

fn test_comptime_for_in_enum_values() {
	$for item in Test.values {
		assert item.name in ['foo', 'bar']
		match item.value {
			.foo {
				println('foo>> item: ${item.name}')
				assert item.value == .foo
			}
			.bar {
				println('foo>> item: ${item.name}')
				assert item.value == .bar
			}
		}

		if item.value == .foo {
			println('foo>> item: ${item.name}')
			assert item.value == .foo
		} else if item.value == .bar {
			println('foo>> item: ${item.name}')
			assert item.value == .bar
		}
	}
}

// `$for member in T.values` must report the bit values of a `@[flag]` enum
// (1, 2, 4, ...), exactly like casting its fields to an integer does.
// See https://github.com/vlang/v/issues/28825
@[flag]
enum FlagPerm {
	read
	write
	exec
}

@[flag]
enum FlagByte as u8 {
	a
	b
	c
	d
	e
	f
	g
	h
}

type FlagPermAlias = FlagPerm

fn flag_values[T]() []i64 {
	mut out := []i64{}
	$for member in T.values {
		out << i64(member.value)
	}
	return out
}

fn flag_members[T]() []T {
	mut out := []T{}
	$for member in T.values {
		out << T(member.value)
	}
	return out
}

fn test_generic_flag_enum_values() {
	assert flag_values[FlagPerm]() == [i64(1), 2, 4]
	assert flag_values[FlagPerm]() == [i64(FlagPerm.read), i64(FlagPerm.write), i64(FlagPerm.exec)]
	assert flag_values[FlagByte]() == [i64(1), 2, 4, 8, 16, 32, 64, 128]
	assert flag_values[FlagPermAlias]() == [i64(1), 2, 4]
}

fn test_generic_flag_enum_values_round_trip() {
	assert flag_members[FlagPerm]() == [FlagPerm.read, .write, .exec]
	assert flag_members[FlagByte]().last() == FlagByte.h
}

fn test_direct_flag_enum_values() {
	mut names := []string{}
	mut values := []int{}
	$for member in FlagPerm.values {
		names << member.name
		values << int(member.value)
	}
	assert names == ['read', 'write', 'exec']
	assert values == [1, 2, 4]
}
