// vtest vflags: -autofree -gc none
struct Conf {
	name string
	path string
}

fn test_struct_update_from_local_pointer() {
	base := Conf{'a', 'b'}
	p := &base
	c := Conf{
		...p
		path: 'c'
	}
	assert c.name == 'a'
	assert c.path == 'c'
	assert c.name + c.path == 'ac'
}
