module main

fn test_oneof_rejects_explicit_field_labels() {
	for label in ['repeated', 'optional', 'required'] {
		source := 'syntax = "proto3";
message Demo {
	oneof choice { ${label} string names = 1; int32 id = 2; }
}'
		if _ := parse_text('choice.proto', source) {
			assert false, 'accepted ${label} inside oneof'
		} else {
			assert err.msg().contains('oneof `choice` members cannot have the `${label}` label')
		}
	}
}

fn test_oneof_leaves_ordinary_field_labels_unchanged() {
	file := parse_text('choice.proto', 'syntax = "proto3";
message Demo {
	repeated string names = 1;
	optional int32 id = 2;
	oneof choice { string text = 3; int32 number = 4; }
}')!
	fields := file.messages[0].fields
	assert fields[0].label == .repeated
	assert fields[1].label == .optional
	assert fields[2].label == .optional
	assert fields[2].oneof == 'choice'
}
