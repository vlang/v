module main

fn test_trailing_comments_stay_with_their_fields() {
	file := parse_text('size.proto', 'syntax = "proto3";
message Size {
  // Width.
  int32 width = 1; // in pixels
  // Display name.
  string name = 2;
  map<string, int32> sizes = 3; /* by region
    * in pixels */
  oneof unit {
    int32 em = 4; // relative
    int32 pt = 5; // absolute
  }
  int32 height = 6;
}
')!
	fields := file.messages[0].fields
	assert fields[0].comments == ['Width.', 'in pixels']
	assert fields[1].comments == ['Display name.']
	assert fields[2].comments == ['by region', 'in pixels']
	assert fields[3].comments == ['relative']
	assert fields[4].comments == ['absolute']
	assert fields[5].comments.len == 0
}

fn test_trailing_comments_stay_with_their_enum_values() {
	file := parse_text('color.proto', 'syntax = "proto3";
enum Color {
  // Red.
  RED = 0; // the default
  GREEN = 1 [deprecated = true]; /* old */
  // Blue.
  BLUE = 2;
}
')!
	values := file.enums[0].values
	assert values[0].comments == ['Red.', 'the default']
	assert values[1].comments == ['old']
	assert values[2].comments == ['Blue.']
}

fn test_trailing_comments_stay_with_their_rpcs() {
	file := parse_text('greeter.proto', 'syntax = "proto3";
message Text {}
service Greeter {
  rpc Hello(Text) returns (Text); // first
  rpc Wave(Text) returns (Text) {} // second
  rpc Nod(Text) returns (Text) {
    // third
    option deprecated = true;
  }
  // Bye.
  rpc Bye(Text) returns (Text);
}
')!
	rpcs := file.services[0].rpcs
	assert rpcs[0].comments == ['first']
	assert rpcs[1].comments == ['second']
	assert rpcs[2].comments == ['third']
	assert rpcs[3].comments == ['Bye.']
}
