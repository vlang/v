interface NestedIsNamed {
	name() string
}

interface NestedIsIdentity {
	id() int
}

interface NestedIsKind {
	kind() string
}

interface NestedIsNever {
	never() int
}

struct NestedIsOne {
	n int
}

fn (v NestedIsOne) name() string {
	return 'one'
}

fn (v NestedIsOne) id() int {
	return v.n
}

fn (v NestedIsOne) kind() string {
	return 'one-kind'
}

struct NestedIsTwo {
	n int
}

fn (v NestedIsTwo) name() string {
	return 'two'
}

fn (v NestedIsTwo) id() int {
	return v.n
}

struct NestedIsNamedOnly {}

fn (v NestedIsNamedOnly) name() string {
	return 'named'
}

type NestedIsValue = NestedIsNamed | int

fn nested_is_match(value NestedIsValue) int {
	match value {
		NestedIsNamed {
			if value is NestedIsIdentity {
				return value.id()
			}
			return -1
		}
		int {
			return -2
		}
	}
}

fn nested_is_if(value NestedIsValue) int {
	if value is NestedIsNamed {
		if value is NestedIsIdentity {
			return value.id()
		}
		return -1
	}
	return -2
}

fn nested_is_negated(value NestedIsValue) int {
	if value is NestedIsNamed {
		if value !is NestedIsIdentity {
			return -1
		} else {
			return value.id()
		}
	}
	return -2
}

fn nested_is_three_levels(value NestedIsValue) string {
	if value is NestedIsNamed {
		if value is NestedIsIdentity {
			if value is NestedIsKind {
				return value.kind()
			}
			return 'no-kind'
		}
		return 'no-id'
	}
	return 'int'
}

fn nested_is_unrelated(value NestedIsValue) bool {
	if value is NestedIsNamed {
		if value is NestedIsNever {
			return true
		}
	}
	return false
}

fn test_nested_sum_interface_match_is_interface() {
	assert nested_is_match(NestedIsValue(NestedIsNamed(NestedIsOne{7}))) == 7
	assert nested_is_match(NestedIsValue(NestedIsNamed(NestedIsTwo{11}))) == 11
	assert nested_is_match(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_match(NestedIsValue(13)) == -2
}

fn test_nested_sum_interface_if_is_interface() {
	assert nested_is_if(NestedIsValue(NestedIsNamed(NestedIsOne{9}))) == 9
	assert nested_is_if(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_if(NestedIsValue(4)) == -2
}

fn test_nested_sum_interface_negated_and_repeated_tests() {
	assert nested_is_negated(NestedIsValue(NestedIsNamed(NestedIsOne{17}))) == 17
	assert nested_is_negated(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_three_levels(NestedIsValue(NestedIsNamed(NestedIsOne{5}))) == 'one-kind'
	assert nested_is_three_levels(NestedIsValue(NestedIsNamed(NestedIsTwo{3}))) == 'no-kind'
	assert nested_is_three_levels(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == 'no-id'
	assert nested_is_three_levels(NestedIsValue(1)) == 'int'
}

fn test_preserve_existing_interface_and_sum_tests() {
	x := NestedIsNamed(NestedIsOne{42})
	y := NestedIsNamed(NestedIsNamedOnly{})
	assert x.name() == 'one'
	assert y.name() == 'named'
	assert !nested_is_unrelated(NestedIsValue(x))
	assert !nested_is_unrelated(NestedIsValue(y))
	assert !nested_is_unrelated(NestedIsValue(8))
	assert y !is NestedIsIdentity
	assert x is NestedIsIdentity
	assert x is NestedIsKind
}

type NestedIsAlias1 = NestedIsValue
type NestedIsAlias2 = NestedIsAlias1

struct NestedIsHolder {
	value NestedIsValue
}

fn nested_is_plain_param(value NestedIsValue) string {
	if value is NestedIsNamed {
		return value.name()
	}
	return 'int'
}

fn nested_is_plain_pointer(value &NestedIsValue) string {
	if value is NestedIsNamed {
		return value.name()
	}
	return 'int'
}

fn nested_is_plain_generic[T](value T) string {
	if value is NestedIsNamed {
		return value.name()
	}
	return 'int'
}

fn test_preserve_existing_sum_interface_operand_forms() {
	holder := NestedIsHolder{ value: NestedIsValue(NestedIsNamed(NestedIsOne{2})) }
	if holder.value is NestedIsNamed {
		assert holder.value.name() == 'one'
	} else {
		assert false
	}
	values := [NestedIsValue(NestedIsNamed(NestedIsOne{3})), NestedIsValue(12)]
	if values[0] is NestedIsNamed {
		assert values[0].name() == 'one'
	} else {
		assert false
	}
	mut mutable := NestedIsValue(NestedIsNamed(NestedIsOne{4}))
	if mutable is NestedIsNamed {
		assert mutable.name() == 'one'
	} else {
		assert false
	}
	mutable = NestedIsValue(12)
	assert nested_is_plain_param(mutable) == 'int'
	assert nested_is_plain_param(NestedIsValue(NestedIsNamed(NestedIsOne{5}))) == 'one'
	pointer_value := NestedIsValue(NestedIsNamed(NestedIsOne{6}))
	assert nested_is_plain_pointer(&pointer_value) == 'one'
	assert nested_is_plain_generic[NestedIsValue](pointer_value) == 'one'
	alias2 := NestedIsAlias2(NestedIsAlias1(NestedIsValue(NestedIsNamed(NestedIsOne{7}))))
	if alias2 is NestedIsNamed {
		assert alias2.name() == 'one'
	} else {
		assert false
	}
	captured := NestedIsValue(NestedIsNamed(NestedIsOne{8}))
	f := fn [captured] () string {
		if captured is NestedIsNamed {
			return captured.name()
		}
		return 'int'
	}
	assert f() == 'one'
}

fn nested_is_concrete_after_sum(value NestedIsValue) int {
	if value is NestedIsNamed {
		if value is NestedIsOne {
			return value.n
		}
		return -1
	}
	return -2
}

fn nested_is_inner_interface_match(value NestedIsValue) int {
	if value is NestedIsNamed {
		match value {
			NestedIsIdentity {
				return value.id()
			}
			else {
				return -1
			}
		}
	}
	return -2
}

struct NestedIsAliasField {
	value NestedIsAlias1
}

fn test_nested_sum_interface_concrete_and_inner_match() {
	assert nested_is_concrete_after_sum(NestedIsValue(NestedIsNamed(NestedIsOne{23}))) == 23
	assert nested_is_concrete_after_sum(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_concrete_after_sum(NestedIsValue(13)) == -2
	assert nested_is_inner_interface_match(NestedIsValue(NestedIsNamed(NestedIsOne{29}))) == 29
	assert nested_is_inner_interface_match(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_inner_interface_match(NestedIsValue(13)) == -2
}

fn test_nested_sum_interface_alias_field_tests() {
	both := NestedIsAliasField{ value: NestedIsAlias1(NestedIsValue(NestedIsNamed(NestedIsOne{37}))) }
	only := NestedIsAliasField{ value: NestedIsAlias1(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) }
	if both.value is NestedIsNamed {
		if both.value is NestedIsIdentity {
			assert both.value.id() == 37
		} else {
			assert false
		}
	}
	if only.value is NestedIsNamed {
		if only.value !is NestedIsIdentity {
			assert only.value.name() == 'named'
		} else {
			assert false
		}
	}
}

fn test_nested_sum_interface_mutable_concrete_and_match() {
	mut concrete := NestedIsValue(NestedIsNamed(NestedIsOne{41}))
	if mut concrete is NestedIsNamed {
		if mut concrete is NestedIsOne {
			assert concrete.n == 41
		} else {
			assert false
		}
	}
	mut matched := NestedIsValue(NestedIsNamed(NestedIsOne{43}))
	if mut matched is NestedIsNamed {
		match mut matched {
			NestedIsIdentity {
				assert matched.id() == 43
			}
			else {
				assert false
			}
		}
	}
}

fn nested_is_match_concrete_arm(value NestedIsValue) int {
	if value is NestedIsNamed {
		match value {
			NestedIsOne {
				return value.id()
			}
			else {
				return -1
			}
		}
	}
	return -2
}

fn nested_is_match_same_interface_arm(value NestedIsValue) int {
	if value is NestedIsNamed {
		if value is NestedIsIdentity {
			match value {
				NestedIsIdentity {
					return value.id()
				}
				else {
					return -1
				}
			}
		}
	}
	return -2
}

fn nested_is_match_third_interface_arm(value NestedIsValue) string {
	if value is NestedIsNamed {
		if value is NestedIsIdentity {
			match value {
				NestedIsKind {
					return value.kind()
				}
				else {
					return 'no-kind'
				}
			}
		}
	}
	return 'no-id'
}

fn test_nested_sum_match_additional_smartcast_arms() {
	assert nested_is_match_concrete_arm(NestedIsValue(NestedIsNamed(NestedIsOne{73}))) == 73
	assert nested_is_match_concrete_arm(NestedIsValue(NestedIsNamed(NestedIsTwo{74}))) == -1
	assert nested_is_match_concrete_arm(NestedIsValue(12)) == -2
	assert nested_is_match_same_interface_arm(NestedIsValue(NestedIsNamed(NestedIsOne{83}))) == 83
	assert nested_is_match_same_interface_arm(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -2
	assert nested_is_match_third_interface_arm(NestedIsValue(NestedIsNamed(NestedIsOne{91}))) == 'one-kind'
	assert nested_is_match_third_interface_arm(NestedIsValue(NestedIsNamed(NestedIsTwo{92}))) == 'no-kind'
}

fn nested_is_pointer_nested(value &NestedIsValue) int {
	if value is NestedIsNamed {
		if value is NestedIsIdentity {
			return value.id()
		}
		return -1
	}
	return -2
}

fn test_nested_sum_interface_pointer_to_sum() {
	both := NestedIsValue(NestedIsNamed(NestedIsOne{101}))
	only := NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))
	other := NestedIsValue(3)
	assert nested_is_pointer_nested(&both) == 101
	assert nested_is_pointer_nested(&only) == -1
	assert nested_is_pointer_nested(&other) == -2
}

fn test_nested_sum_interface_selector_match_subject() {
	holder := NestedIsHolder{ value: NestedIsValue(NestedIsNamed(NestedIsOne{103})) }
	if holder.value is NestedIsNamed {
		match holder.value {
			NestedIsIdentity {
				assert holder.value.id() == 103
			}
			else {
				assert false
			}
		}
	} else {
		assert false
	}
}

type NestedIsPointerValue = &NestedIsNamed | int

fn test_nested_sum_interface_pointer_variant() {
	boxed := NestedIsNamed(NestedIsOne{107})
	value := NestedIsPointerValue(&boxed)
	if value is &NestedIsNamed {
		if value is NestedIsIdentity {
			assert value.id() == 107
		} else {
			assert false
		}
	} else {
		assert false
	}
}

fn test_preserve_plain_interface_after_assert_smartcast() {
	animal := NestedIsNamed(NestedIsOne{109})
	assert animal is NestedIsOne
	if animal is NestedIsOne {
		assert animal.n == 109
	} else {
		assert false
	}
	assert animal is NestedIsOne
}

fn nested_is_pointer_concrete_pattern(value NestedIsValue) string {
	if value is NestedIsNamed {
		if value is &NestedIsOne {
			return 'ptr'
		}
		return 'no'
	}
	return 'int'
}

fn test_nested_sum_interface_pointer_concrete_pattern() {
	assert nested_is_pointer_concrete_pattern(NestedIsValue(NestedIsNamed(NestedIsOne{109}))) == 'ptr'
	assert nested_is_pointer_concrete_pattern(NestedIsValue(5)) == 'int'
}

fn nested_is_negated_guard_interface(value NestedIsValue) int {
	if value is NestedIsNamed {
		if value !is NestedIsIdentity {
			return -1
		}
		return value.id()
	}
	return -2
}

fn nested_is_negated_guard_concrete(value NestedIsValue) int {
	match value {
		NestedIsNamed {
			if value !is NestedIsOne {
				return -1
			}
			return value.n
		}
		int {
			return -2
		}
	}
}

fn test_nested_sum_interface_negated_early_return_guard() {
	assert nested_is_negated_guard_interface(NestedIsValue(NestedIsNamed(NestedIsOne{21}))) == 21
	assert nested_is_negated_guard_interface(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_negated_guard_interface(NestedIsValue(2)) == -2
	assert nested_is_negated_guard_concrete(NestedIsValue(NestedIsNamed(NestedIsOne{22}))) == 22
	assert nested_is_negated_guard_concrete(NestedIsValue(NestedIsNamed(NestedIsTwo{23}))) == -1
	assert nested_is_negated_guard_concrete(NestedIsValue(3)) == -2
}

fn nested_is_chain_interface(value NestedIsValue) int {
	if value is NestedIsNamed && value is NestedIsIdentity {
		return value.id()
	}
	return -1
}

fn nested_is_chain_concrete(value NestedIsValue) int {
	if value is NestedIsNamed && value is NestedIsOne {
		return value.n
	}
	return -1
}

fn nested_is_chain_three(value NestedIsValue) string {
	if value is NestedIsNamed && (value is NestedIsIdentity && value is NestedIsKind) {
		return value.kind()
	}
	return 'none'
}

fn test_nested_sum_interface_and_chain() {
	assert nested_is_chain_interface(NestedIsValue(NestedIsNamed(NestedIsOne{31}))) == 31
	assert nested_is_chain_interface(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == -1
	assert nested_is_chain_interface(NestedIsValue(4)) == -1
	assert nested_is_chain_concrete(NestedIsValue(NestedIsNamed(NestedIsOne{32}))) == 32
	assert nested_is_chain_concrete(NestedIsValue(NestedIsNamed(NestedIsTwo{33}))) == -1
	assert nested_is_chain_concrete(NestedIsValue(5)) == -1
	assert nested_is_chain_three(NestedIsValue(NestedIsNamed(NestedIsOne{1}))) == 'one-kind'
	assert nested_is_chain_three(NestedIsValue(NestedIsNamed(NestedIsTwo{2}))) == 'none'
}

fn nested_as_concrete(value NestedIsValue) int {
	if value is NestedIsNamed {
		one := value as NestedIsOne
		return one.n
	}
	return -1
}

fn nested_as_concrete_pointer(value NestedIsValue) int {
	if value is NestedIsNamed {
		one := value as &NestedIsOne
		return one.n
	}
	return -1
}

fn nested_as_interface(value NestedIsValue) int {
	match value {
		NestedIsNamed {
			identity := value as NestedIsIdentity
			return identity.id()
		}
		int {
			return -1
		}
	}
}

fn nested_as_same_interface(value NestedIsValue) string {
	if value is NestedIsNamed {
		named := value as NestedIsNamed
		return named.name()
	}
	return 'int'
}

fn nested_as_concrete_capture(value NestedIsValue, mut recovered []string) {
	defer {
		if msg := recover() {
			recovered << msg
		}
	}
	_ = nested_as_concrete(value)
}

fn nested_as_concrete_pointer_capture(value NestedIsValue, mut recovered []string) {
	defer {
		if msg := recover() {
			recovered << msg
		}
	}
	_ = nested_as_concrete_pointer(value)
}

type NestedIErrorSum = int | IError

fn nested_ierror_is_none(value NestedIErrorSum) string {
	if value is IError {
		if value is none {
			return 'none'
		}
		return 'err:${value.msg()}'
	}
	return 'int'
}

fn test_nested_sum_interface_as_cast() {
	assert nested_as_concrete(NestedIsValue(NestedIsNamed(NestedIsOne{41}))) == 41
	assert nested_as_concrete(NestedIsValue(6)) == -1
	mut bad_val := []string{}
	nested_as_concrete_capture(NestedIsValue(NestedIsNamed(NestedIsTwo{41})), mut bad_val)
	assert bad_val.len == 1 && bad_val[0] == 'as cast: cannot cast `main.NestedIsTwo` to `main.NestedIsOne`', bad_val.str()
	assert nested_as_concrete_pointer(NestedIsValue(NestedIsNamed(NestedIsOne{42}))) == 42
	mut bad_ptr := []string{}
	nested_as_concrete_pointer_capture(NestedIsValue(NestedIsNamed(NestedIsTwo{42})), mut bad_ptr)
	assert bad_ptr.len == 1 && bad_ptr[0] == 'as cast: cannot cast `main.NestedIsTwo` to `main.NestedIsOne`', bad_ptr.str()
	assert nested_as_interface(NestedIsValue(NestedIsNamed(NestedIsOne{43}))) == 43
	assert nested_as_interface(NestedIsValue(NestedIsNamed(NestedIsTwo{44}))) == 44
	assert nested_as_same_interface(NestedIsValue(NestedIsNamed(NestedIsNamedOnly{}))) == 'named'
	assert nested_as_same_interface(NestedIsValue(7)) == 'int'
}

fn test_nested_sum_ierror_is_none() {
	assert nested_ierror_is_none(NestedIErrorSum(IError(none))) == 'none'
	assert nested_ierror_is_none(NestedIErrorSum(error('boom'))) == 'err:boom'
	assert nested_ierror_is_none(NestedIErrorSum(9)) == 'int'
}
