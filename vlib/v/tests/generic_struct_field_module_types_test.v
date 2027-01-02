import generic_struct_field_module_types as m

fn plus_ten(item m.Item) int {
	return item.n + 10
}

fn test_generic_struct_module_field_types_accept_module_values() {
	g := m.G[int]{
		p: m.Pair[int, map[m.Mode]int]{
			a: 1
			b: {
				m.Mode.on: 6
			}
		}
		q: m.Pair[int, fn (m.Item) int]{
			a: 2
			b: plus_ten
		}
	}
	assert g.p.a == 1
	assert g.p.b[m.Mode.on] == 6
	assert g.q.a == 2
	assert m.call_q(g) == 11
}
