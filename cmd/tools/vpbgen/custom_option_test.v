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
