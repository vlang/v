type AliasInts = [3]int
type AliasBytes = [3]u8
type AliasChain = AliasInts
type AliasRows = [2]AliasInts

struct AliasHolder {
mut:
	row   AliasInts
	bytes AliasBytes
}

fn test_default_fixed_array_alias() {
	mut ints := AliasInts{}
	assert ints[0] == 0
	assert ints[1] == 0
	assert ints[2] == 0
	ints[2] = 9
	assert ints[2] == 9
	mut bytes := AliasBytes{}
	bytes[1] = 7
	assert bytes[0] == 0
	assert bytes[1] == 7
	assert bytes[2] == 0
	chain := AliasChain{}
	assert chain[2] == 0
	for value in chain {
		assert value == 0
	}
	mut rows := AliasRows{}
	assert rows[1][2] == 0
	rows[1][2] = 12
	assert rows[0][2] == 0
	assert rows[1][2] == 12
}

fn test_default_fixed_array_alias_field() {
	mut holder := AliasHolder{}
	assert holder.row[0] == 0
	assert holder.row[2] == 0
	assert holder.bytes[2] == 0
	holder.row[2] = 21
	holder.bytes[1] = 8
	assert holder.row[2] == 21
	assert holder.bytes[1] == 8
}
