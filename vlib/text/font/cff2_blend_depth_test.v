module font

// A huge blend operand count must be rejected without overflowing `n * (m + 1)`.
fn test_cff2_blend_rejects_overflowing_operand_count() {
	c := &Cff2{
		var_store:     HvarVarStore{
			axis_count: 1
			datas:      [HvarVarData{
				region_indexes: [0, 1, 2]
			}]
		}
		has_var_store: true
	}
	mut st := Cff2Run{
		c:       c
		stack:   [f64(9e18)]
		vsindex: 0
		blended: [f64(0)]
	}
	st.blend() or {
		assert err.msg().contains('blend'), err.msg()
		return
	}
	assert false, 'expected an error for an overflowing blend operand count'
}
