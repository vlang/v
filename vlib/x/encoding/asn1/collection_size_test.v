module asn1

fn test_sequence_enforces_configured_field_limit() {
	mut seq := Sequence.new()!
	seq.set_size(1)!
	seq.add_element(Integer.from_int(1))!
	mut rejected := false
	seq.add_element(Integer.from_int(2)) or { rejected = true }
	assert rejected
	assert seq.fields().len == 1

	seq.set_size(3)!
	seq.add_element(Integer.from_int(2))!
	rejected = false
	seq.set_size(1) or { rejected = true }
	assert rejected
	seq.add_element(Null{})!
	assert seq.fields().len == 3
}

fn test_set_enforces_configured_field_limit() {
	mut set := Set.new()!
	set.set_size(0)!
	mut rejected := false
	set.add_element(Null{}) or { rejected = true }
	assert rejected
	assert set.fields().len == 0

	set.set_size(1)!
	set.add_element(Integer.from_int(1))!
	rejected = false
	set.add_element(Null{}) or { rejected = true }
	assert rejected
	assert set.fields().len == 1

	set.set_size(3)!
	set.add_element(Integer.from_int(2))!
	rejected = false
	set.set_size(1) or { rejected = true }
	assert rejected
	set.add_element(Null{})!
	assert set.fields().len == 3
}

fn test_unconfigured_collections_round_trip_more_than_64_fields() {
	mut seq := Sequence.new()!
	mut set := Set.new()!
	for i in 0 .. 65 {
		seq.add_element(Integer.from_int(i))!
		set.add_element(Integer.from_int(i))!
	}
	decoded_seq, _ := Sequence.decode(encode(seq)!)!
	decoded_set, _ := Set.decode(encode(set)!)!
	assert decoded_seq.fields().len == 65
	assert decoded_set.fields().len == 65
}
