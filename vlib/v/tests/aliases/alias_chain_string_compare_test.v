type Text = string
type Name = Text
type Label = Name

const name_a = Name('a')
const name_a2 = Name('a')
const name_b = Name('b')

struct Holder {
	name  Name
	label Label
}

fn same_name(a Name, b Name) bool {
	return a == b
}

fn diff_name(a Name, b Name) bool {
	return a != b
}

fn lt_name(a Name, b Name) bool {
	return a < b
}

fn le_name(a Name, b Name) bool {
	return a <= b
}

fn gt_name(a Name, b Name) bool {
	return a > b
}

fn ge_name(a Name, b Name) bool {
	return a >= b
}

fn join_name(a Name, b Name) string {
	return a + b
}

fn same_label(a Label, b Label) bool {
	return a == b
}

fn diff_label(a Label, b Label) bool {
	return a != b
}

fn lt_label(a Label, b Label) bool {
	return a < b
}

fn le_label(a Label, b Label) bool {
	return a <= b
}

fn gt_label(a Label, b Label) bool {
	return a > b
}

fn ge_label(a Label, b Label) bool {
	return a >= b
}

fn join_label(a Label, b Label) string {
	return a + b
}

fn same_name_and_text(a Name, b Text) bool {
	return a == b
}

fn same_name_and_string(a Name, b string) bool {
	return a == b
}

fn same_string_and_name(a string, b Name) bool {
	return a == b
}

fn same_label_and_name(a Label, b Name) bool {
	return a == b
}

fn same_holder_fields(a Holder, b Holder) bool {
	return a.name == b.name && a.label == b.label
}

fn same_deref_name(a &Name, b &Name) bool {
	return *a == *b
}

fn match_name_var(a Name, b Name) bool {
	return match a {
		b { true }
		else { false }
	}
}

fn test_nested_string_alias_comparisons() {
	assert same_name(Name('a'), Name('a'))
	assert !same_name(Name('a'), Name('b'))
	assert !diff_name(Name('a'), Name('a'))
	assert diff_name(Name('a'), Name('b'))
	assert lt_name(Name('a'), Name('b'))
	assert !lt_name(Name('b'), Name('a'))
	assert !lt_name(Name('a'), Name('a'))
	assert le_name(Name('a'), Name('a'))
	assert le_name(Name('a'), Name('b'))
	assert !le_name(Name('b'), Name('a'))
	assert gt_name(Name('b'), Name('a'))
	assert !gt_name(Name('a'), Name('b'))
	assert !gt_name(Name('a'), Name('a'))
	assert ge_name(Name('a'), Name('a'))
	assert ge_name(Name('b'), Name('a'))
	assert !ge_name(Name('a'), Name('b'))
	assert join_name(Name('a'), Name('b')) == 'ab'
	assert Name('a') + 'b' == 'ab'
	assert 'a' + Name('b') == 'ab'
}

fn test_three_level_string_alias_comparisons() {
	assert same_label(Label('x'), Label('x'))
	assert !same_label(Label('x'), Label('y'))
	assert !diff_label(Label('x'), Label('x'))
	assert diff_label(Label('x'), Label('y'))
	assert lt_label(Label('x'), Label('y'))
	assert le_label(Label('x'), Label('x'))
	assert gt_label(Label('y'), Label('x'))
	assert ge_label(Label('y'), Label('y'))
	assert join_label(Label('x'), Label('y')) == 'xy'
	assert Label('z') == Label('z')
	assert Label('z') != Label('w')
}

fn test_mixed_depth_const_field_deref_and_match() {
	assert same_name_and_text(Name('a'), Text('a'))
	assert same_name_and_string(Name('a'), 'a')
	assert same_string_and_name('a', Name('a'))
	assert same_label_and_name(Label('a'), Name('a'))
	assert name_a == name_a2
	assert name_a != name_b
	assert name_a < name_b
	h1 := Holder{
		name:  Name('alpha')
		label: Label('beta')
	}
	h2 := Holder{
		name:  Name('alpha')
		label: Label('beta')
	}
	h3 := Holder{
		name:  Name('gamma')
		label: Label('beta')
	}
	assert same_holder_fields(h1, h2)
	assert !same_holder_fields(h1, h3)
	a := Name('same')
	b := Name('same')
	c := Name('other')
	assert same_deref_name(&a, &b)
	assert !same_deref_name(&a, &c)
	assert match_name_var(a, b)
	assert !match_name_var(a, c)
	assert '${a}' == 'same'
	assert '${Label('ok')}' == 'ok'
}

type OpText = string

fn (a OpText) == (b OpText) bool {
	return string(a).len == string(b).len
}

fn (a OpText) < (b OpText) bool {
	return string(a).len < string(b).len
}

fn (a OpText) + (b OpText) OpText {
	return OpText('${string(a)}:${string(b)}')
}

type OpName = OpText
type OpLabel = OpName
type OpLabels = []OpLabel
type OpLabels2 = OpLabels
type OpPtrSlice = &[]OpLabel
type OpPtrFixed = &[2]OpLabel
type OpPtrMap = &map[string]OpLabel
type OpPtrLabels = &OpLabels
type OpMap = map[string]OpLabel
type OpFixed = [2]OpLabel

type OvrText = string

fn (a OvrText) == (b OvrText) bool {
	return string(a).len == string(b).len
}

fn (a OvrText) < (b OvrText) bool {
	return string(a).len < string(b).len
}

fn (a OvrText) + (b OvrText) OvrText {
	return OvrText('${string(a)}:${string(b)}')
}

type OvrName = OvrText

fn (a OvrName) == (b OvrName) bool {
	return string(a).len != string(b).len
}

fn (a OvrName) + (b OvrName) OvrName {
	return OvrName('${string(a)}/${string(b)}')
}

type OvrLabel = OvrName

type OwnOpName = string

fn (a OwnOpName) == (b OwnOpName) bool {
	return string(a).len == string(b).len
}

fn (a OwnOpName) + (b OwnOpName) OwnOpName {
	return OwnOpName('${string(a)}|${string(b)}')
}

type OpSum = OpName | OwnOpName | int

const op_name_a = OpName('a')
const op_name_b = OpName('b')
const own_op_name_a = OwnOpName('a')
const own_op_name_b = OwnOpName('b')

fn op_smart_eq_inner(s OpSum, b OpName) bool {
	if s is OpName {
		return s == b
	}
	return false
}

fn op_smart_ne_inner(s OpSum, b OpName) bool {
	if s is OpName {
		return s != b
	}
	return true
}

fn op_smart_add_inner(s OpSum, b OpName) string {
	if s is OpName {
		return string(s + b)
	}
	return ''
}

fn op_smart_eq_own(s OpSum, b OwnOpName) bool {
	if s is OwnOpName {
		return s == b
	}
	return false
}

fn op_smart_ne_own(s OpSum, b OwnOpName) bool {
	if s is OwnOpName {
		return s != b
	}
	return true
}

fn op_smart_add_own(s OpSum, b OwnOpName) string {
	if s is OwnOpName {
		return string(s + b)
	}
	return ''
}

fn op_match_eq(a OpName, b OpName) bool {
	return match a {
		b { true }
		else { false }
	}
}

fn test_nested_string_alias_preserves_inner_operators() {
	a := OpName('a')
	b := OpName('b')
	aa := OpName('aa')
	assert a == b
	assert !(a != b)
	assert !(aa < b)
	assert a < aa
	assert aa > b
	assert a <= b
	assert a >= b
	assert string(a + b) == 'a:b'
	assert OpName('a') == OpName('b')
	assert op_name_a == op_name_b
	assert !(op_name_a != op_name_b)
	assert op_match_eq(a, b)
	arr := [OpLabel('x'), OpLabel('y'), OpLabel('zz')]
	assert arr[0] == arr[1]
	assert !(arr[0] != arr[1])
	assert arr[0] < arr[2]
	assert !(arr[2] < arr[1])
	assert string(arr[0] + arr[1]) == 'x:y'
	assert OpLabel('p') == OpLabel('q')
	assert string(OpLabel('p') + OpLabel('q')) == 'p:q'
	aliased_arr := OpLabels([OpLabel('x'), OpLabel('y')])
	assert aliased_arr[0] == aliased_arr[1]
	assert !(aliased_arr[0] != aliased_arr[1])
	assert string(aliased_arr[0] + aliased_arr[1]) == 'x:y'
}

fn test_smartcast_and_const_preserve_string_alias_operators() {
	assert op_smart_eq_inner(OpSum(OpName('a')), OpName('b'))
	assert !op_smart_ne_inner(OpSum(OpName('a')), OpName('b'))
	assert op_smart_add_inner(OpSum(OpName('a')), OpName('b')) == 'a:b'
	assert op_smart_eq_own(OpSum(OwnOpName('a')), OwnOpName('b'))
	assert !op_smart_ne_own(OpSum(OwnOpName('a')), OwnOpName('b'))
	assert op_smart_add_own(OpSum(OwnOpName('a')), OwnOpName('b')) == 'a|b'
	assert own_op_name_a == own_op_name_b
	assert !(own_op_name_a != own_op_name_b)
	assert string(own_op_name_a + own_op_name_b) == 'a|b'
	sum_arr := [OpSum(OpName('a')), OpSum(OwnOpName('a'))]
	if sum_arr[0] is OpName {
		assert sum_arr[0] == OpName('b')
		assert !(sum_arr[0] != OpName('b'))
		assert string(sum_arr[0] + OpName('b')) == 'a:b'
	} else {
		assert false
	}
	if sum_arr[1] is OwnOpName {
		assert sum_arr[1] == OwnOpName('b')
		assert !(sum_arr[1] != OwnOpName('b'))
		assert string(sum_arr[1] + OwnOpName('b')) == 'a|b'
	} else {
		assert false
	}
	sum_map := {
		'inner': OpSum(OpName('a'))
		'own':   OpSum(OwnOpName('a'))
	}
	// Direct map-index smartcast on a sum type value requires `unsafe` without `or {}`.
	unsafe {
		if sum_map['inner'] is OpName {
			assert sum_map['inner'] == OpName('b')
			assert string(sum_map['inner'] + OpName('b')) == 'a:b'
		} else {
			assert false
		}
		if sum_map['own'] is OwnOpName {
			assert sum_map['own'] == OwnOpName('b')
			assert string(sum_map['own'] + OwnOpName('b')) == 'a|b'
		} else {
			assert false
		}
	}
	inner_entry := sum_map['inner'] or { panic('missing inner') }
	if inner_entry is OpName {
		assert inner_entry == OpName('b')
		assert string(inner_entry + OpName('b')) == 'a:b'
	} else {
		assert false
	}
	own_entry := sum_map['own'] or { panic('missing own') }
	if own_entry is OwnOpName {
		assert own_entry == OwnOpName('b')
		assert string(own_entry + OwnOpName('b')) == 'a|b'
	} else {
		assert false
	}
}

fn test_aliased_containers_and_outer_override_operators() {
	labels := OpLabels([OpLabel('x'), OpLabel('y')])
	labels2 := OpLabels2(labels)
	assert labels2[0] == labels2[1]
	assert string(labels2[0] + labels2[1]) == 'x:y'
	raw_slice := [OpLabel('x'), OpLabel('y')]
	ptr_slice := OpPtrSlice(&raw_slice)
	assert ptr_slice[0] == ptr_slice[1]
	assert string(ptr_slice[0] + ptr_slice[1]) == 'x:y'
	raw_fixed := [OpLabel('x'), OpLabel('y')]!
	ptr_fixed := unsafe { OpPtrFixed(&raw_fixed) }
	// Explicit dereference is needed because indexing a `&[N]T` alias directly
	// does not auto-deref the fixed-array pointer in codegen.
	assert (*ptr_fixed)[0] == (*ptr_fixed)[1]
	assert string((*ptr_fixed)[0] + (*ptr_fixed)[1]) == 'x:y'
	raw_map := {
		'a': OpLabel('x')
		'b': OpLabel('y')
	}
	ptr_map := OpPtrMap(&raw_map)
	assert ptr_map['a'] == ptr_map['b']
	assert string(ptr_map['a'] + ptr_map['b']) == 'x:y'
	ptr_labels := OpPtrLabels(&labels)
	assert ptr_labels[0] == ptr_labels[1]
	assert string(ptr_labels[0] + ptr_labels[1]) == 'x:y'
	op_map := OpMap(raw_map)
	assert op_map['a'] == op_map['b']
	assert string(op_map['a'] + op_map['b']) == 'x:y'
	op_fixed := OpFixed(raw_fixed)
	assert op_fixed[0] == op_fixed[1]
	assert string(op_fixed[0] + op_fixed[1]) == 'x:y'
	assert !(OvrName('a') == OvrName('b'))
	assert OvrName('a') == OvrName('bb')
	assert string(OvrName('a') + OvrName('b')) == 'a/b'
	assert OvrName('a') < OvrName('bb')
	assert !(OvrName('aa') < OvrName('b'))
	assert !(OvrLabel('a') == OvrLabel('b'))
	assert OvrLabel('a') == OvrLabel('bb')
	assert string(OvrLabel('a') + OvrLabel('b')) == 'a/b'
	assert OvrLabel('a') < OvrLabel('bb')
	assert !(OvrLabel('aa') < OvrLabel('b'))
}
