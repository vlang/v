// vtest vflags: -d ownership
// Indexing a field reads only that field: another field of the same value can have moved.
struct Record {
mut:
	name  string
	items []string
	nums  []int
}

struct Holder {
mut:
	record  Record
	records []Record
}

fn new_record() Record {
	return Record{
		name:  'a'.clone()
		items: ['b'.clone()]
		nums:  [1]
	}
}

fn consume(s string) string {
	return s
}

fn test_index_a_field_after_another_field_moved() {
	record := new_record()
	name := record.name
	assert consume(name) == 'a'
	assert record.nums[0] == 1
	n := record.nums[0]
	assert n == 1
	assert record.items[0] == 'b'
}

fn test_index_a_nested_field_after_another_field_moved() {
	mut holder := Holder{
		record:  new_record()
		records: [new_record()]
	}
	holder.records[0].nums[0]++
	name := holder.record.name
	assert consume(name) == 'a'
	assert holder.records[0].nums[0] == 2
	assert holder.record.items[0] == 'b'
	assert holder.record.nums[0] == 1
}
