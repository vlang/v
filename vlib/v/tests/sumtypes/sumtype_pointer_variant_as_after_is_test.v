struct CastPattern {
	n int
}

struct CastTrack {
	x int
}

type CastObject = &CastPattern | &CastTrack

struct CastElement {
	obj CastObject
}

struct CastReference {
	obj &CastObject
}

fn cast_pointer_field(e &CastElement) int {
	if e.obj is &CastPattern {
		p := e.obj as &CastPattern
		return p.n
	}
	if e.obj is &CastTrack {
		p := e.obj as &CastTrack
		return p.x
	}
	return -1
}

fn cast_value_field(e CastElement) int {
	if e.obj is &CastPattern {
		return (e.obj as &CastPattern).n
	}
	return -1
}

fn cast_sum_reference(e &CastReference) int {
	if e.obj is &CastPattern {
		return (e.obj as &CastPattern).n
	}
	return -1
}

fn test_explicit_pointer_variant_cast_after_field_smartcast() {
	pattern := &CastPattern{7}
	track := &CastTrack{11}
	assert cast_pointer_field(&CastElement{pattern}) == 7
	assert cast_pointer_field(&CastElement{track}) == 11
	assert cast_value_field(CastElement{pattern}) == 7
	object := CastObject(pattern)
	assert cast_sum_reference(&CastReference{&object}) == 7
}

fn test_pointer_variant_cast_preserves_pointer_identity() {
	pattern := &CastPattern{23}
	e := CastElement{pattern}
	if e.obj is &CastPattern {
		assert (e.obj as &CastPattern) == pattern
	} else {
		assert false
	}
	local := CastObject(pattern)
	if local is &CastPattern {
		assert (local as &CastPattern) == pattern
	}
	assert (e.obj as &CastPattern) == pattern
}
