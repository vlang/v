struct Ids_ {
mut:
	ids map[string]int
}

fn main() {
	mut a := &Ids_{
		ids: {
			'a': 1
			'b': 2
		}
	}
	mut b := &Ids_{ ...*a }
	unsafe { map_clone_sharing_keys(&b.ids, &b.ids) }
	b.ids['c'] = 3
	b.ids['a'] = 9
	println(a.ids.len)
	println(a.ids['a'])
	println(b.ids.len)
	a.ids['d'] = 3
	println(b.ids.len)
	mut c := Ids_{ ...*a }
	unsafe { map_clone_sharing_keys(&c.ids, &a.ids) }
	c.ids['q'] = 3
	println(a.ids.len)
	mut m := {
		'a': 1
	}
	n := {
		'z': 1
	}
	unsafe { map_clone_sharing_keys(&m, &n) }
	m['k'] = 3
	println(n.len)
	println(m.len)
}
