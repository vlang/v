module main

struct Blob {
	label int
}

fn (mut b Blob) str() string {
	return ''
}

struct Labels {
	blobs map[int]Blob
}

fn break_it() Labels {
	mut a := Labels{}
	return a
}

fn test_map_auto_str_with_mut_receiver() {
	mut a := break_it()
	assert a.blobs.len == 0
}

struct Inner {
	value int
}

struct Outer {
	value map[string]&Inner
}

fn test_map_value_ref_interp() {
	outer := Outer{
		value: {
			'test': &Inner{
				value: 1
			}
		}
	}
	expected := "Outer{
    value: {'test': &Inner{
        value: 1
    }}
}"
	assert '${outer}' == expected
}
