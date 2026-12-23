// Regression test for https://github.com/vlang/v/issues/35691: a schema struct
// selected by name (`import encoder { XML }`) must validate and materialize
// like a qualified `encoder.XML` use.
module main

import encoder { XML }

@[XML('person')]
struct Person {
	name string
	age  int
}

fn test_selective_import_of_attribute_schema() {
	_ := encoder.encode[Person]()
	mut names := []string{}
	$for attr in Person.attributes {
		$if attr is XML {
			names << attr.name
		}
	}
	assert names == ['person']
}
