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

struct ChoiceHolder {
	choice Choice
}

fn checks_selector_address(holder ChoiceHolder) bool {
	saved := voidptr(&holder.choice)
	if holder.choice !is Wrapped || voidptr(&holder.choice) != saved {
		return false
	}
	return true
}

fn checks_index_address(items []Choice) bool {
	saved := voidptr(&items[0])
	if items[0] !is Wrapped || voidptr(&items[0]) != saved {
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
	assert checks_selector_address(ChoiceHolder{wrapped})
	assert !checks_selector_address(ChoiceHolder{leaf})
	assert checks_index_address([wrapped])
	assert !checks_index_address([leaf])
}

struct FirstValue {
	value int
}

struct SecondValue {
	prefix int
	value  int
}

type Item = FirstValue | SecondValue

fn retag(mut items []Item) bool {
	items[0] = SecondValue{ prefix: 41, value: 42 }
	return false
}

fn test_or_rechecks_shared_field_after_indexed_sum_changes() {
	mut items := [Item(FirstValue{ value: 1 })]
	// Reading through the stale FirstValue layout would read prefix.
	if items[0] !is FirstValue || retag(mut items) || items[0].value != 42 {
		assert false
	}
	assert items[0] is SecondValue
}

struct ItemBag {
mut:
	items []Item
}

fn (mut b ItemBag) retag() bool {
	b.items[0] = SecondValue{ prefix: 41, value: 42 }
	return false
}

fn (b &ItemBag) empty() bool {
	return b.items.len == 0
}

fn test_or_rechecks_shared_field_after_mutating_method() {
	mut bag := ItemBag{ items: [Item(FirstValue{ value: 1 })] }
	if bag.items[0] !is FirstValue || bag.retag() || bag.items[0].value != 42 {
		assert false
	}
	assert bag.items[0] is SecondValue
}

fn test_or_keeps_variant_after_read_only_and_unrelated_methods() {
	bag := ItemBag{ items: [Item(SecondValue{ prefix: 7 })] }
	mut other := ItemBag{ items: [Item(FirstValue{})] }
	if bag.items[0] !is SecondValue || bag.empty() || other.retag() || bag.items[0].prefix != 7 {
		assert false
	}
	assert other.items[0] is SecondValue
}

struct Node {
	minimum int
}

struct NodeHolder {
	node ?Node
}

fn touch(mut log []int) bool {
	log << 1
	return false
}

fn has_nonpositive_minimum(holder NodeHolder, mut log []int) bool {
	if holder.node == none || touch(mut log) || holder.node.minimum > 0 {
		return false
	}
	return true
}

fn test_or_keeps_optional_selector_after_unrelated_mutation() {
	mut log := []int{}
	assert !has_nonpositive_minimum(NodeHolder{}, mut log)
	assert log.len == 0
	assert has_nonpositive_minimum(NodeHolder{ node: Node{ minimum: 0 } }, mut log)
	assert !has_nonpositive_minimum(NodeHolder{ node: Node{ minimum: 1 } }, mut log)
	assert log == [1, 1]
}
