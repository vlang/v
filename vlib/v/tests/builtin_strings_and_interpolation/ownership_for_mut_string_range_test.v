// vtest vflags: -d ownership -gc none

struct RangeGrid {
mut:
	header []string
}

struct DropCounter implements Drop {
mut:
	drops &int
}

fn (mut counter DropCounter) drop() {
	unsafe {
		*counter.drops += 1
	}
}

fn test_assigning_string_range_in_mut_array_loop_binding_updates_elements() {
	mut values := ['yore', 'yaya']
	for mut value in values {
		value = value[1..2]
	}
	assert values == ['o', 'a']

	mut fixed := ['yore', 'yaya']!
	for mut value in fixed {
		value = value[1..2]
	}
	assert fixed == ['o', 'a']!
}

fn test_assigning_string_range_in_mut_struct_field_loop_binding_updates_elements() {
	mut grid := RangeGrid{
		header: ['yore', 'yaya']
	}
	for mut value in grid.header {
		value = value[1..2]
	}
	assert grid.header == ['o', 'a']
}

fn test_assigning_string_range_in_indexed_mut_array_loop_binding_updates_elements() {
	mut values := ['yore', 'yaya']
	for i, mut value in values {
		value = value[1..2]
		assert values[i] == if i == 0 { 'o' } else { 'a' }
	}
	assert values == ['o', 'a']
}

fn test_assigning_string_range_in_mut_map_value_loop_binding_updates_values() {
	mut values := {
		'a': 'yore'
		'b': 'yaya'
	}
	for _, mut value in values {
		value = value[1..3]
	}
	assert values['a'] == 'or'
	assert values['b'] == 'ay'
}

fn test_replacing_mut_loop_binding_drops_previous_value() {
	mut drops := 0
	mut items := [DropCounter{ drops: &drops }, DropCounter{ drops: &drops }]
	for mut item in items {
		item = DropCounter{ drops: &drops }
	}
	assert drops == 2
}

fn test_self_assigning_mut_loop_binding_keeps_storage_valid() {
	mut values := ['ab'.repeat(2), 'cd'.repeat(2)]
	for mut value in values {
		value = value
	}
	assert values == ['abab', 'cdcd']
}

struct SpreadNames {
mut:
	name string
	list []string
}

fn replace_name_through_spread(mut h SpreadNames) {
	h = SpreadNames{
		...h
		name: 'n'.repeat(2)
	}
}

fn test_spreading_mut_param_keeps_retained_fields() {
	mut h := SpreadNames{
		name: 'a'.repeat(3)
		list: ['x'.repeat(2), 'y'.repeat(2)]
	}
	replace_name_through_spread(mut h)
	replacement := ['q'.repeat(2), 'r'.repeat(2)]
	assert h.name == 'nn'
	assert h.list == ['xx', 'yy']
	assert replacement == ['qq', 'rr']
}

struct SpreadHolder {
mut:
	name    string
	list    []string
	kept    DropCounter
	changed DropCounter
}

fn test_spreading_mut_loop_binding_drops_only_replaced_fields() {
	mut drops := 0
	mut hs := [
		SpreadHolder{
			name:    'b'.repeat(2)
			list:    ['z'.repeat(2)]
			kept:    DropCounter{
				drops: &drops
			}
			changed: DropCounter{
				drops: &drops
			}
		},
	]
	for mut x in hs {
		x = SpreadHolder{
			...x
			name:    'c'.repeat(2)
			changed: DropCounter{
				drops: &drops
			}
		}
	}
	assert drops == 1
	assert hs[0].name == 'cc'
	assert hs[0].list == ['zz']
	for mut x in hs {
		x = SpreadHolder{
			...x
			name: 'd'.repeat(2)
			list: x.list
		}
	}
	assert drops == 1
	assert hs[0].name == 'dd'
	assert hs[0].list == ['zz']
}

fn test_spreading_local_drops_only_replaced_fields() {
	mut drops := 0
	mut h := SpreadHolder{
		name:    'e'.repeat(2)
		list:    ['w'.repeat(2)]
		kept:    DropCounter{
			drops: &drops
		}
		changed: DropCounter{
			drops: &drops
		}
	}
	h = SpreadHolder{
		...h
		changed: DropCounter{
			drops: &drops
		}
	}
	assert drops == 1
	assert h.name == 'ee'
	assert h.list == ['ww']
}

fn test_struct_literal_reusing_mut_loop_binding_fields_drops_only_replaced_fields() {
	mut drops := 0
	mut hs := [
		SpreadHolder{
			name:    'b'.repeat(2)
			list:    ['z'.repeat(2)]
			kept:    DropCounter{
				drops: &drops
			}
			changed: DropCounter{
				drops: &drops
			}
		},
	]
	for mut x in hs {
		x = SpreadHolder{
			name:    'd'.repeat(2)
			list:    x.list
			kept:    x.kept
			changed: DropCounter{
				drops: &drops
			}
		}
	}
	assert drops == 1
	assert hs[0].name == 'dd'
	assert hs[0].list == ['zz']
	replacement := ['q'.repeat(2), 'r'.repeat(2)]
	assert hs[0].list == ['zz']
	assert replacement == ['qq', 'rr']
}

fn test_struct_literal_reusing_local_fields_drops_only_replaced_fields() {
	mut drops := 0
	mut h := SpreadHolder{
		name:    'e'.repeat(2)
		list:    ['w'.repeat(2)]
		kept:    DropCounter{
			drops: &drops
		}
		changed: DropCounter{
			drops: &drops
		}
	}
	h = SpreadHolder{
		name:    'f'.repeat(2)
		list:    h.list
		kept:    h.kept
		changed: DropCounter{
			drops: &drops
		}
	}
	assert drops == 1
	assert h.name == 'ff'
	assert h.list == ['ww']
	replacement := ['q'.repeat(2), 'r'.repeat(2)]
	assert h.list == ['ww']
	assert replacement == ['qq', 'rr']
}

struct EmbeddedNames {
mut:
	blist []string
}

struct EmbeddingHolder {
	EmbeddedNames
mut:
	name string
}

fn test_struct_literal_reusing_promoted_field_of_mut_loop_binding_keeps_it() {
	mut hs := [
		EmbeddingHolder{
			name:          'b'.repeat(2)
			EmbeddedNames: EmbeddedNames{
				blist: ['z'.repeat(2)]
			}
		},
	]
	for mut x in hs {
		x = EmbeddingHolder{
			name:          'd'.repeat(2)
			EmbeddedNames: EmbeddedNames{
				blist: x.blist
			}
		}
	}
	replacement := ['q'.repeat(2), 'r'.repeat(2)]
	assert hs[0].name == 'dd'
	assert hs[0].blist == ['zz']
	assert replacement == ['qq', 'rr']
}

fn test_struct_literal_reusing_promoted_field_of_local_keeps_it() {
	mut h := EmbeddingHolder{
		name:          'b'.repeat(2)
		EmbeddedNames: EmbeddedNames{
			blist: ['z'.repeat(2)]
		}
	}
	h = EmbeddingHolder{
		name:          'd'.repeat(2)
		EmbeddedNames: EmbeddedNames{
			blist: h.blist
		}
	}
	replacement := ['q'.repeat(2), 'r'.repeat(2)]
	assert h.name == 'dd'
	assert h.blist == ['zz']
	assert replacement == ['qq', 'rr']
}

fn names_len(names []string) int {
	return names.len
}

fn test_copying_mut_loop_binding_clones_it() {
	mut values := ['a'.repeat(2), 'b'.repeat(2)]
	mut copies := []string{}
	for mut value in values {
		copy := value
		value = 'c'.repeat(2)
		copies << copy
	}
	assert values == ['cc', 'cc']
	assert copies == ['aa', 'bb']
}

fn test_copying_mut_loop_binding_field_clones_it() {
	mut hs := [
		SpreadNames{
			name: 'b'.repeat(2)
			list: ['z'.repeat(2)]
		},
	]
	mut lens := 0
	for mut x in hs {
		list := x.list
		lens += list.len + names_len(x.list)
		x = SpreadNames{
			name: 'd'.repeat(2)
			list: ['y'.repeat(2)]
		}
		assert list == ['zz']
	}
	assert lens == 2
	assert hs[0].name == 'dd'
	assert hs[0].list == ['yy']
}

fn test_struct_literal_moving_locals_into_mut_loop_binding_keeps_them() {
	mut hs := [
		SpreadNames{
			name: 'b'.repeat(2)
			list: ['z'.repeat(2)]
		},
	]
	for mut x in hs {
		list := x.list
		x = SpreadNames{
			name: 'd'.repeat(2)
			list: list
		}
	}
	replacement := ['q'.repeat(2), 'r'.repeat(2)]
	assert hs[0].list == ['zz']
	for mut x in hs {
		list := ['w'.repeat(2)]
		x = SpreadNames{
			name: 'e'.repeat(2)
			list: list
		}
	}
	other := ['s'.repeat(2), 't'.repeat(2)]
	assert hs[0].name == 'ee'
	assert hs[0].list == ['ww']
	assert replacement == ['qq', 'rr']
	assert other == ['ss', 'tt']
}

struct TaggedItem {
mut:
	name string
	tags []string
}

fn first_mut_loop_binding(mut values []string) string {
	for mut value in values {
		return value
	}
	return ''
}

fn first_mut_loop_binding_name(mut items []TaggedItem) string {
	for mut item in items {
		return item.name
	}
	return ''
}

fn first_mut_loop_binding_tags(mut items []TaggedItem) []string {
	for mut item in items {
		return item.tags
	}
	return []string{}
}

fn test_returning_mut_loop_binding_or_field_copies_it() {
	mut values := ['abc'.repeat(2), 'def'.repeat(2)]
	first := first_mut_loop_binding(mut values)
	values[0] = 'x'.repeat(2)
	assert first == 'abcabc'
	assert values == ['xx', 'defdef']

	mut items := [TaggedItem{
		name: 'n'.repeat(3)
		tags: ['t'.repeat(2)]
	}]
	name := first_mut_loop_binding_name(mut items)
	mut tags := first_mut_loop_binding_tags(mut items)
	tags[0] = 'q'.repeat(2)
	items[0] = TaggedItem{}
	assert name == 'nnn'
	assert tags == ['qq']
	assert items.len == 1
}

fn drop_first_char_of_first(mut values []string) {
	values[0] = values[0][1..]
}

fn drop_first_char_of_name(mut item TaggedItem) {
	item.name = item.name[1..]
}

fn test_passing_mut_loop_binding_field_as_mut_argument_reborrows_it() {
	mut items := [TaggedItem{
		name: 'n'.repeat(2)
		tags: ['t'.repeat(2)]
	}]
	for mut item in items {
		drop_first_char_of_first(mut item.tags)
		drop_first_char_of_name(mut item)
	}
	assert items[0].tags == ['t']
	assert items[0].name == 'n'
}
