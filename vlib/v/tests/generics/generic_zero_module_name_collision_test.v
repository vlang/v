import json2

// The decoder uses $zero(T) for a nested null. Its own json2.Doc has different fields.
struct Doc {
	title string = 'untitled'
}

struct Envelope {
	doc Doc
}

fn test_generic_zero_keeps_the_callers_type_and_field_defaults() {
	envelope := json2.decode[Envelope]('{"doc":null}')!
	assert envelope.doc.title == 'untitled'
}
