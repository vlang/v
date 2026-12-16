interface NestedMatchNamed {
	name() string
}

interface NestedMatchIdentity {
	id() int
}

interface NestedMatchKind {
	kind() string
}

struct NestedMatchBoth {}

fn (v NestedMatchBoth) name() string {
	return 'both'
}

fn (v NestedMatchBoth) id() int {
	return 7
}

fn (v NestedMatchBoth) kind() string {
	return 'kind'
}

type NestedMatchConcreteValue = NestedMatchBoth | NestedMatchIdentity | int

fn nested_match_concrete_variant(value NestedMatchConcreteValue) string {
	if value is NestedMatchBoth {
		match value {
			NestedMatchIdentity { return 'identity' }
			else { return 'concrete' }
		}
	}
	return 'other'
}

fn test_nested_sum_match_preserves_concrete_variant_tags() {
	assert nested_match_concrete_variant(NestedMatchConcreteValue(NestedMatchBoth{})) == 'concrete'
	assert nested_match_concrete_variant(NestedMatchConcreteValue(NestedMatchIdentity(NestedMatchBoth{}))) == 'other'
	assert nested_match_concrete_variant(NestedMatchConcreteValue(3)) == 'other'
}

type NestedMatchInterfaceValue = NestedMatchNamed | NestedMatchIdentity | int

fn nested_match_interface_variant(value NestedMatchInterfaceValue) string {
	if value is NestedMatchNamed {
		assert value !is NestedMatchIdentity
		match value {
			NestedMatchIdentity { return 'identity' }
			else { return 'named' }
		}
	}
	return 'other'
}

fn test_nested_sum_match_preserves_declared_interface_variant_tags() {
	assert nested_match_interface_variant(NestedMatchInterfaceValue(NestedMatchNamed(NestedMatchBoth{}))) == 'named'
	assert nested_match_interface_variant(NestedMatchInterfaceValue(NestedMatchIdentity(NestedMatchBoth{}))) == 'other'
	assert nested_match_interface_variant(NestedMatchInterfaceValue(3)) == 'other'
	mut value := NestedMatchInterfaceValue(NestedMatchNamed(NestedMatchBoth{}))
	if mut value is NestedMatchNamed {
		match mut value {
			NestedMatchIdentity {
				assert false
			}
			else {
				assert value.name() == 'both'
			}
		}
	} else {
		assert false
	}
}

fn test_nested_sum_match_can_mix_sum_variants_and_interface_patterns() {
	value := NestedMatchInterfaceValue(NestedMatchNamed(NestedMatchBoth{}))
	if value is NestedMatchNamed {
		match value {
			NestedMatchIdentity {
				assert false
			}
			NestedMatchKind {
				assert value.kind() == 'kind'
			}
			else {
				assert false
			}
		}
		result := match value {
			NestedMatchIdentity { 'wrong' }
			NestedMatchKind { value.kind() }
			else { 'missing' }
		}
		assert result == 'kind'
	} else {
		assert false
	}
}

type NestedMatchSingleInterfaceValue = NestedMatchNamed | int

type NestedMatchRepeatedValue = NestedMatchNamed | NestedMatchBoth | int

fn test_nested_sum_repeated_interface_checks_preserve_the_sum_context() {
	value := NestedMatchRepeatedValue(NestedMatchNamed(NestedMatchBoth{}))
	if value is NestedMatchNamed {
		assert value !is NestedMatchBoth
		if value is NestedMatchNamed {
			assert value !is NestedMatchBoth
			match value {
				NestedMatchBoth {
					assert false
				}
				else {
					assert value.name() == 'both'
				}
			}
		} else {
			assert false
		}
		if value !is NestedMatchNamed {
			assert false
		} else {
			assert value !is NestedMatchBoth
		}
		match value {
			NestedMatchNamed {
				assert value !is NestedMatchBoth
			}
			else {
				assert false
			}
		}
	} else {
		assert false
	}
}

fn test_nested_sum_match_after_a_further_interface_narrowing() {
	value := NestedMatchSingleInterfaceValue(NestedMatchNamed(NestedMatchBoth{}))
	if value is NestedMatchNamed {
		if value is NestedMatchIdentity {
			match value {
				NestedMatchNamed {
					assert value.name() == 'both'
				}
				else {
					assert false
				}
			}
		} else {
			assert false
		}
	} else {
		assert false
	}
}
