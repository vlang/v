// vtest ownership
// vtest vflags: -autofree -gc none
// A struct named C must not inherit the native `C.free` declaration as its `free()` method,
// so copying one out of an array must not require moving it.
struct C {
	text string
	flag bool
}

fn test_struct_named_c_can_be_copied() {
	list := [C{
		text: 'a'.repeat(2)
	}]
	for c in list {
		copied := C{
			...c
			flag: true
		}
		assert copied.text == 'aa'
		assert copied.flag
		assert c.text == 'aa'
		assert !c.flag
	}
	assert list.len == 1
}
