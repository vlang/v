module main

fn test_message_fields_avoid_generated_encode_methods() {
	file := parse_text('job.proto', 'syntax = "proto3";
enum Operation { ENCODE = 0; }
message Job {
	bool encode = 1;
	map<string, string> encodeWith = 2;
}')!
	res := resolve_files([file], 'demo')!
	assert res.errors.len == 0, res.errors.str()
	assert res.enums[0].values[0].name == 'encode'
	fields := res.messages[0].fields
	assert fields[0].name == 'encode_'
	assert fields[0].proto_name == 'encode'
	assert fields[1].name == 'encode_with_'
	assert fields[1].proto_name == 'encodeWith'
	codec := emit_codec(res)
	assert codec.contains('encode_ bool')
	assert codec.contains('encode_with_ map[string]string')
	assert codec.contains('msg.encode_')
	assert codec.contains('out.encode_with_')
}

fn test_escaped_encode_field_still_checks_for_collisions() {
	file := parse_text('job.proto', 'syntax = "proto3";
message Job { bool encode = 1; bool encode_ = 2; }')!
	res := resolve_files([file], 'demo')!
	assert res.errors.len == 1
	assert res.errors[0].contains('collides with field `encode`')
}
