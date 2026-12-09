struct PointerAliasItem {
mut:
	count int
}

type ItemPointer = &PointerAliasItem

type ItemPointerChain = ItemPointer

fn bump_pointer_alias(mut item ItemPointer) int {
	item.count++
	item.count += 2
	return item.count
}

fn bump_pointer_alias_chain(mut item ItemPointerChain) int {
	item.count = item.count + 4
	return item.count
}

fn test_mut_pointer_alias_field_read_and_write() {
	mut item := PointerAliasItem{}
	mut pointer := ItemPointer(&item)
	assert bump_pointer_alias(mut pointer) == 3
	assert item.count == 3
	assert pointer.count == 3
	assert bump_pointer_alias(mut pointer) == 6
	assert item.count == 6
}

fn test_mut_pointer_alias_chain_field_read_and_write() {
	mut item := PointerAliasItem{ count: 1 }
	mut pointer := ItemPointerChain(ItemPointer(&item))
	assert bump_pointer_alias_chain(mut pointer) == 5
	assert item.count == 5
	assert pointer.count == 5
}
