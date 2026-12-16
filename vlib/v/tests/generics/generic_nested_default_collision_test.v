import json2
import v.tests.generics.comptime_zero_collision as callee

// callee.Doc has other fields. `json2` has no type of this name.
struct Doc {
	title string = 'untitled'
	n     int    = 3
}

struct Outer {
	doc Doc
}

struct FixedOuter {
	docs [2]Doc
}

fn test_decode_keeps_the_defaults_of_a_nested_struct() {
	assert json2.decode[Outer]('{}')!.doc == Doc{}
	assert json2.decode[Outer]('{"doc":{"n":8}}')!.doc == Doc{
		n: 8
	}
	assert json2.decode[[]Outer]('[{}]')![0].doc.title == 'untitled'
	assert json2.decode[FixedOuter]('{}')!.docs[1].title == 'untitled'
}

fn test_decode_keeps_the_defaults_in_a_generic_struct_of_another_module() {
	assert json2.decode[callee.Wrap[Doc]]('{}')!.value == Doc{}
	assert json2.decode[callee.Wrap[callee.Doc]]('{}')!.value.root == 7
}
