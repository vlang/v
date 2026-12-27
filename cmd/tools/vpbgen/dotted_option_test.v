module main

fn test_dotted_field_options_leave_packed_intact() {
	file := parse_text('options.proto', 'syntax = "proto3";
message Ping {
	string id = 1 [(rules.string).min_len = 3];
	repeated int32 ids = 2 [features.enforce_utf8 = true, packed = false,
		rules.(extra.check).packed = true, (packed) = true];
}')!
	fields := file.messages[0].fields
	assert fields[0].packed_option == ''
	assert fields[1].packed_option == 'false'
}

fn test_dotted_option_name_requires_a_part_after_each_dot() {
	if _ := parse_text('options.proto', 'syntax = "proto3";
message Ping { string id = 1 [(rules.string). = 3]; }') {
		assert false, 'accepted an option name ending in a dot'
	} else {
		assert err.msg().contains('expected an option name')
	}
}
