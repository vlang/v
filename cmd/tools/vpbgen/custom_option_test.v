module main

fn test_custom_options_consume_the_value_and_semicolon() {
	file := parse_text('custom.proto', 'syntax = "proto3";
package demo;
option (my_company.team) = "core";
message Ping {
  option (my_company.settings) = { nested: { text: "}" } };
  string id = 1;
}
enum Status {
  option (allow_alias) = true;
  UNKNOWN = 0;
}
service Echo {
  option (my_company.level) = demo.NORMAL;
  rpc Send(Ping) returns (Ping);
}
')!
	assert file.messages[0].fields[0].name == 'id'
	assert !file.enums[0].allow_alias
	assert file.enums[0].values[0].name == 'UNKNOWN'
	assert file.services[0].rpcs[0].name == 'Send'
}

fn test_signed_exponents_in_options() {
	file := parse_text('scale.proto', 'syntax = "proto3";
option (offset) = -2E+4;
option (mask) = 0xDEAD;
option (rate) = 3e12;
message Sample { int32 a = 1 [(scale) = 1.5e-3, (bits) = -0X1E, deprecated = true]; }
')!
	assert file.messages[0].fields[0].number == 1
}

fn test_reject_malformed_option_exponents() {
	for literal in ['1e-3e+4', '1E2e3', '1.5e+2E-1', '1e', '1e+', '1.5E-', '2ee3', '1e-3.4'] {
		for declaration in [
			'option (scale) = ${literal};',
			'message Sample { int32 a = 1 [(scale) = ${literal}]; }',
		] {
			parse_text('invalid.proto', 'syntax = "proto3"; ${declaration}') or { continue }
			assert false, 'accepted ${declaration}'
		}
	}
}

fn test_hex_digit_is_not_an_exponent() {
	mut scanner := new_scanner('-0X1E-3')
	assert scanner.next()!.text == '-0X1E'
	assert scanner.next()!.text == '-3'
}

fn test_reject_floats_in_integer_positions() {
	for declaration in [
		'message Sample { int32 a = 1e-3; }',
		'enum Status { ZERO = 0; LOW = 2E+4; }',
		'message Sample { reserved 1e-3; }',
		'message Sample { reserved 1 to 2E+4; }',
		'message Sample { int32 a = 1.5; }',
	] {
		parse_text('invalid.proto', 'syntax = "proto3"; ${declaration}') or { continue }
		assert false, 'accepted ${declaration}'
	}
}

fn test_adjacent_string_literals_in_options() {
	mut p := new_parser('opt.proto', 'option java_package = "com.example."\n    "project";')!
	name, value := p.read_option()!
	assert p.errors.len == 0, p.errors.join_lines()
	assert name == 'java_package'
	assert value == 'com.example.project'

	mut p2 := new_parser('doc.proto', 'option (custom.doc) = "line 1\\n"\n    // middle comment\n    \'line 2\\t\'\n    /* block comment */\n    "\\"q\\""\'\\\'e\\\\\'"ok";')!
	name2, value2 := p2.read_option()!
	assert p2.errors.len == 0, p2.errors.join_lines()
	assert name2 == '(custom.doc)'
	assert value2 == 'line 1\nline 2\t"q"\'e\\ok'

	file := parse_text('adjacent.proto', 'syntax = "proto3";
package demo;
option java_package = "com.example."
    "project";
option (my_company.tag) = "a""b" \'c\';
message Ping {
  option (my_company.doc) = "msg "
    "doc";
  option (my_company.settings) = { text: "x" "y" };
  string id = 1 [(custom.note) = "hello " "world", (custom.boolish) = "true" "false"];
  repeated int32 ids = 2 [(custom.multi) = "first "
    \'second\'
    "third", packed = false];
  map<string, string> labels = 3 [(custom.map_note) = "k" "v"];
  oneof kind {
    option (custom.oneof_note) = "o" "1";
    string text = 4 [(custom.oneof_field_note) = "f" "4"];
  }
  repeated int32 string_packed_false = 5 [packed = "false" "true"];
  repeated string string_packed_true = 6 [packed = "true" "false"];
}
enum Status {
  option (custom.enum_note) = "e" "1";
  UNKNOWN = 0 [(custom.val_note) = "v" "0"];
}
enum StringAlias {
  option allow_alias = "tr" "ue";
  ZERO = 0;
}
service Echo {
  option (custom.svc_note) = "s" "1";
  rpc Send(Ping) returns (Ping) {
    option (custom.rpc_note) = "r" "1";
  }
}
')!
	assert file.messages[0].fields[0].name == 'id'
	assert file.messages[0].fields[1].packed_option == 'false'
	assert file.messages[0].fields[2].name == 'labels'
	assert file.messages[0].fields[3].name == 'text'
	assert file.messages[0].fields[4].packed_option == ''
	assert file.messages[0].fields[5].packed_option == ''
	assert file.enums[0].values[0].name == 'UNKNOWN'
	assert !file.enums[1].allow_alias
	assert file.services[0].rpcs[0].name == 'Send'
}

fn test_reject_invalid_adjacent_strings() {
	for source in [
		'syntax = "proto" "3";',
		'syntax = "proto3"; import "a" "b";',
		'syntax = "proto3"; option java_package = "a" "b" 1;',
		'syntax = "proto3"; option java_package = "a" "b"',
		'syntax = "proto3"; option (a) = "a" "unterminated',
		'syntax = "proto3"; message M { string s = 1 [(x) = "a" "b" 1]; }',
	] {
		parse_text('invalid.proto', source) or { continue }
		assert false, 'accepted ${source}'
	}
}
