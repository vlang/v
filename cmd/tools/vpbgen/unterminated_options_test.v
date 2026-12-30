module main

fn parse_errors(text string) !string {
	parse_text('broken.proto', 'syntax = "proto3";\n${text}') or { return err.msg() }
	return error('the schema parses')
}

fn test_unterminated_field_options_are_reported() {
	assert parse_errors('message M { int32 a = 1 [deprecated = true; }')!.contains('expected `]` but found `;`')
	assert parse_errors('message M { int32 a = 1 [deprecated = true\n\tint32 b = 2;\n}')!.contains('3:2: expected `]` but found `int32`')
	for text in [
		'message M { int32 a = 1 [',
		'message M { int32 a = 1 [deprecated',
		'message M { int32 a = 1 [deprecated =',
		'message M { int32 a = 1 [deprecated = true',
		'message M { int32 a = 1 [deprecated = true,',
		'message M { map<string, string> a = 1 [deprecated = true',
		'message M { oneof o { int32 a = 1 [deprecated = true',
		'enum E { ZERO = 0 [deprecated = true',
	] {
		assert parse_errors(text)!.contains('expected `]` but found ``'), text
	}
}

fn test_field_option_lists_still_parse() {
	file := parse_text('api.proto', 'syntax = "proto3";
message M {
	repeated int32 a = 1 [deprecated = true, packed = false, (custom.option).name = {x: [1, 2]}];
	int32 b = 2 [json_name = "bee"];
}')!
	assert file.messages[0].fields[0].packed_option == 'false'
	assert file.messages[0].fields[1].name == 'b'
}

fn test_misplaced_tokens_in_a_body_are_reported() {
	assert parse_errors('enum E { 5 }')!.contains('could not parse a statement in enum `E`')
	assert parse_errors('enum E { ZERO = 0 5; }')!.contains('could not parse a statement in enum `E`')
	assert parse_errors('message M { oneof o { 5 } }')!.contains('could not parse a statement in oneof `o`')
}
