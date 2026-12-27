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
