module main

fn test_enum_rejects_reserved_numbers_and_names_in_any_order() {
	file := parse_text('color.proto', 'syntax = "proto3";
package demo;
enum Color {
	NONE = 0;
	reserved 2;
	RED = 2;
	reserved "RED";
}
')!
	res := resolve_files([file], 'demo')!
	assert res.errors.len == 2, res.errors.str()
	assert res.errors[0].contains('demo.Color.RED uses enum number 2')
	assert res.errors[1].contains('demo.Color.RED uses a name the schema reserves')
}

fn test_nested_enum_reserved_ranges_use_signed_enum_bounds() {
	file := parse_text('nested.proto', 'syntax = "proto3";
package demo;
message Outer {
	enum Status {
		NONE = 0;
		reserved -3 to -1, 10 to max;
		NEGATIVE = -1;
		OK = 9;
		HIGH = 600000000;
	}
}
')!
	res := resolve_files([file], 'demo')!
	assert res.errors.len == 2, res.errors.str()
	assert res.errors[0].contains('demo.Outer.Status.NEGATIVE uses enum number -1')
	assert res.errors[1].contains('demo.Outer.Status.HIGH uses enum number 600000000')
}
