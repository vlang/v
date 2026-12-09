import sum_cast_main_arg as ds

struct SumCastView {
	x int
}

fn test_imported_generic_sum_cast_keeps_main_type_argument() {
	leaf := ds.leaf(SumCastView{ x: 1 })
	assert leaf is ds.Leaf[SumCastView]
	if leaf is ds.Leaf[SumCastView] {
		assert leaf.value.x == 1
	}
	assert ds.split[SumCastView]() is ds.Split
	for item in ds.repeated(SumCastView{ x: 2 }) {
		assert item is ds.Leaf[SumCastView]
		if item is ds.Leaf[SumCastView] {
			assert item.value.x == 2
		}
	}
	replaced := ds.replaced(SumCastView{ x: 3 })
	assert replaced[0] is ds.Split
	if replaced[1] is ds.Leaf[SumCastView] {
		assert replaced[1].value.x == 3
	} else {
		assert false
	}
}

fn test_imported_generic_sum_cast_handles_nested_and_module_types() {
	nested := ds.leaf([SumCastView{ x: 4 }])
	assert nested is ds.Leaf[[]SumCastView]
	if nested is ds.Leaf[[]SumCastView] {
		assert nested.value[0].x == 4
	}
	local := ds.local_leaf()
	assert local is ds.Leaf[ds.LocalView]
	if local is ds.Leaf[ds.LocalView] {
		assert local.value.x == 42
	}
	foreign := ds.leaf(ds.LocalView{ x: 5 })
	assert foreign is ds.Leaf[ds.LocalView]
	if foreign is ds.Leaf[ds.LocalView] {
		assert foreign.value.x == 5
	}
}
