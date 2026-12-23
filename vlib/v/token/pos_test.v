module token

fn test_pos_constructors_store_file_local_offsets() {
	pos := new_pos(3, 42)
	assert pos.id == 3
	assert pos.offset == 42
	assert pos.end == 42
	assert pos.meta == 0
	assert pos.is_valid()
	// File id 0 is the empty position: nothing points into it.
	assert !new_pos(0, 7).is_valid()
	span := new_span(2, 10, 25)
	assert span.id == 2
	assert span.offset == 10
	assert span.end == 25
	// A span never ends before it starts: an inverted end is clamped.
	clamped := new_span(2, 10, 4)
	assert clamped.offset == 10
	assert clamped.end == 10
	assert pos.str() == '{ offset: 42, end: 42, id: 3 }'
	position := Position{
		filename: 'x.v'
		offset:   42
		line:     3
		column:   5
	}
	assert position.str() == 'x.v:3:5'
}

fn test_reported_column_and_type_text_id_share_meta() {
	base := new_span(1, 10, 13)
	assert base.reported_column() == 0
	assert base.type_text_id() == 0
	columned := base.with_reported_column(7)
	assert columned.reported_column() == 7
	assert columned.type_text_id() == 0
	// A negative column is ignored, and the column field is 15 bits wide.
	assert base.with_reported_column(-1).reported_column() == 0
	assert base.with_reported_column(32767).reported_column() == 32767
	assert base.with_reported_column(32768).reported_column() == 0
	typed := base.with_type_text_id(9)
	assert typed.type_text_id() == 9
	assert typed.reported_column() == 0
	assert base.with_type_text_id(0).type_text_id() == 0
	assert base.with_type_text_id(32767).type_text_id() == 32767
	assert base.with_type_text_id(32768).type_text_id() == 0
	// A position carrying a diagnostic column keeps it: the column wins over a
	// type identity until the column is cleared.
	both := columned.with_type_text_id(9)
	assert both.reported_column() == 7
	assert both.type_text_id() == 0
	assert columned.with_reported_column(0).with_type_text_id(9).type_text_id() == 9
}

fn test_source_quick_sum_survives_a_clone() {
	mut fs := FileSet.new()
	mut f := fs.add_file('a.v', 3)
	assert !f.has_source_quick_sum()
	sum := quick_sum(c'abc', 3)
	f.set_source_quick_sum(sum)
	assert f.has_source_quick_sum()
	assert f.source_quick_sum() == sum
}
