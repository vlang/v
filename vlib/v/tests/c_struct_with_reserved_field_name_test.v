import v.tests.testdata.c_interop

struct Holder {
mut:
	record ?c_interop.Record
}

fn test_c_struct_with_reserved_field_name() {
	mut holder := Holder{
		record: none
	}
	holder.record = c_interop.new_record(7, 13)
	text := holder.record?.str()
	assert text.contains('type: 7')
	assert text.contains('module: 13')
}
