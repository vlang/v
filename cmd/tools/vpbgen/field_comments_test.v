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
