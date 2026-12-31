struct MyStruct {
mut:
	v int
}

fn inc(mut s MyStruct) {
	s.v++
}

fn test_for_in_mut_with_ptrs() {
	mut ex1 := [&MyStruct{
		v: 1
	}]

	for mut c in ex1 { // c is **MyStruct whereas I would expect it to be *MyStruct
		inc(mut *c) // Need to de-reference c
	}
	assert ex1[0].v == 2

	mut ex2 := [&MyStruct{
		v: 1
	}]

	for mut c in ex2 {
		inc(mut c) // We can see that we're not incrementing the correct memory location as we're incrementing the reference to c :/
	}
	assert ex2[0].v == 2
}

pub struct AA {
	id string
}

pub struct BB {
pub mut:
	arr []&AA
}

fn test_for_in_mut_reference_selector_val() {
	mut bb := BB{
		arr: [&AA{
			id: 'Test1'
		}, &AA{
			id: 'Test2'
		}]
	}

	mut ret := []string{}
	for mut aa in bb.arr {
		println(aa.id)
		ret << aa.id
	}
	println(ret)
	assert ret == ['Test1', 'Test2']
}

struct CompositePtrItem {
mut:
	id   int
	tags []string
}

type CompositePtrAlias = &CompositePtrItem
type CompositePtrAliasB = CompositePtrAlias

fn match_ptr_in_mut_loop(target &MyStruct, mut items []&MyStruct) bool {
	for mut x in items {
		if target == x && x == target {
			return true
		}
	}
	return false
}

fn match_ptr_in_mut_param(mut p &MyStruct, target &MyStruct) bool {
	return p == target && target == p
}

fn match_ptr_in_mut_param_value(mut p &CompositePtrItem, expected_id int, expected_tags []string) bool {
	local := &CompositePtrItem{
		id:   expected_id
		tags: expected_tags.clone()
	}
	return local == p && p == local
}

fn match_alias_ptr_in_mut_param_value(mut p CompositePtrAlias, expected_id int, expected_tags []string) bool {
	local := &CompositePtrItem{
		id:   expected_id
		tags: expected_tags.clone()
	}
	return p == local && local == p
}

fn match_multihop_alias_ptr_in_mut_param(mut p CompositePtrAliasB, expected_id int, expected_tags []string) bool {
	local_b := CompositePtrAliasB(&CompositePtrItem{
		id:   expected_id
		tags: expected_tags.clone()
	})
	return p == local_b && local_b == p
}

fn match_composite_in_mut_loop(target &CompositePtrItem, mut items []&CompositePtrItem) bool {
	for mut x in items {
		if target == x && x == target {
			return true
		}
	}
	return false
}

fn match_generic_mut_ptr[T](mut p T, other T) bool {
	return p == other && other == p
}

fn test_for_in_mut_ptr_equality() {
	mut first := &MyStruct{
		v: 10
	}
	mut second := &MyStruct{
		v: 20
	}
	mut items := [first, second]
	assert match_ptr_in_mut_loop(first, mut items)
	assert !match_ptr_in_mut_loop(&MyStruct{ v: 99 }, mut items)

	local_same := &MyStruct{
		v: 10
	}
	mut found := false
	for mut x in items {
		if local_same == x && x == local_same {
			found = true
		}
	}
	assert found

	assert match_ptr_in_mut_param(mut items[0], first)
	assert !match_ptr_in_mut_param(mut items[0], local_same)
	assert !match_ptr_in_mut_param(mut items[1], first)

	mut comp := &CompositePtrItem{
		id:   7
		tags: ['a', 'b']
	}
	mut comps := [comp]
	local_comp := &CompositePtrItem{
		id:   7
		tags: ['a', 'b']
	}
	assert match_composite_in_mut_loop(comp, mut comps)
	mut matched_comp := false
	for mut x in comps {
		if local_comp == x && x == local_comp {
			matched_comp = true
		}
	}
	assert matched_comp

	mut nil_comp := &CompositePtrItem(unsafe { nil })
	mut nil_comps := [nil_comp]
	mut matched_nil := false
	for mut x in nil_comps {
		if x == nil_comp && nil_comp == x && isnil(x) {
			matched_nil = true
		}
	}
	assert matched_nil

	mut nil_s := &MyStruct(unsafe { nil })
	assert match_generic_mut_ptr[&MyStruct](mut first, first)
	assert !match_generic_mut_ptr[&MyStruct](mut nil_s, first)
	assert match_generic_mut_ptr[&MyStruct](mut nil_s, nil_s)
	assert match_ptr_in_mut_param_value(mut comps[0], 7, ['a', 'b'])
	assert !match_ptr_in_mut_param_value(mut comps[0], 99, ['a', 'b'])

	mut alias_comps := [CompositePtrAlias(comp)]
	mut matched_alias := false
	for mut x in alias_comps {
		if local_comp == x && x == local_comp {
			matched_alias = true
		}
	}
	assert matched_alias
	assert match_alias_ptr_in_mut_param_value(mut alias_comps[0], 7, ['a', 'b'])
	assert !match_alias_ptr_in_mut_param_value(mut alias_comps[0], 99, ['a', 'b'])

	mut alias_b_comps := [CompositePtrAliasB(comp)]
	local_b := CompositePtrAliasB(&CompositePtrItem{
		id:   7
		tags: ['a', 'b']
	})
	local_b_diff := CompositePtrAliasB(&CompositePtrItem{
		id:   99
		tags: ['a', 'b']
	})
	assert local_b == CompositePtrAliasB(&CompositePtrItem{
		id:   7
		tags: ['a', 'b']
	})
	assert local_b != local_b_diff
	mut matched_alias_b := false
	for mut x in alias_b_comps {
		if local_b == x && x == local_b && local_b_diff != x && x != local_b_diff {
			matched_alias_b = true
		}
	}
	assert matched_alias_b
	assert match_multihop_alias_ptr_in_mut_param(mut alias_b_comps[0], 7, ['a', 'b'])
	assert !match_multihop_alias_ptr_in_mut_param(mut alias_b_comps[0], 99, ['a', 'b'])
}
