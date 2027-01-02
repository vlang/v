struct FieldDefaultBox[T] {
	v T = 'a'
}

struct FieldDefaultOuter {
	b FieldDefaultBox[int]
}

struct FieldDefaultWrap[T] {
	b FieldDefaultBox[T]
}

struct FieldDefaultWrapInit[T] {
	b FieldDefaultBox[T] = FieldDefaultBox[T]{}
}

struct FieldDefaultPair[T, U] {
	a T = 'x'
	b U = 1
}

struct FieldDefaultInferred[T] {
	a T
	b T = 'a'
}

struct FieldDefaultEmbedOuter {
	FieldDefaultBox[int]
	x int
}

struct FieldDefaultEmbedOnly {
	FieldDefaultBox[int]
}

struct FieldDefaultGenericEmbed[T] {
	FieldDefaultBox[T]
	x int
}

struct FieldDefaultMid[T] {
	FieldDefaultBox[T]
}

struct FieldDefaultTop {
	FieldDefaultMid[int]
}

type FieldDefaultSum[T] = FieldDefaultBox[T] | int
type FieldDefaultSumSecond[T] = int | FieldDefaultBox[T]
type FieldDefaultArrAlias[T] = []FieldDefaultBox[T]
type FieldDefaultFixedAlias[T] = [2]FieldDefaultBox[T]

@[params]
struct FieldDefaultParams[T] {
	a int
	v T = 'a'
}

struct FieldDefaultCastBox[T] {
	v T = T(42)
}

struct FieldDefaultNameBox[T] {
	v T = T.name
}

fn make_field_default_box[T]() FieldDefaultBox[T] {
	return FieldDefaultBox[T]{}
}

fn read_field_default_box(b FieldDefaultBox[int]) int {
	return b.v
}

fn clone_generic_embed[T](e FieldDefaultGenericEmbed[T]) FieldDefaultGenericEmbed[T] {
	return FieldDefaultGenericEmbed[T]{
		...e
		x: 9
	}
}

fn map_or_default[T](m map[string]FieldDefaultBox[T], def T) FieldDefaultBox[T] {
	return m['k'] or {
		FieldDefaultBox[T]{
			v: def
		}
	}
}

fn map_if_guard[T](m map[string]FieldDefaultBox[T], def T) T {
	if val := m['k'] {
		return val.v
	}
	return def
}

fn map_assign_val[T](mut m map[string]FieldDefaultBox[T], x T) {
	m['k'] = FieldDefaultBox[T]{
		v: x
	}
}

fn make_field_default_sum[T]() FieldDefaultSum[T] {
	return FieldDefaultSum[T]{}
}

fn make_field_default_sum_second[T]() FieldDefaultSumSecond[T] {
	return FieldDefaultSumSecond[T]{}
}

fn make_alias_cap[T](x T) FieldDefaultArrAlias[T] {
	mut a := FieldDefaultArrAlias[T]{cap: 1}
	a << FieldDefaultBox[T]{
		v: x
	}
	return a
}

fn make_alias_init[T](x T) FieldDefaultArrAlias[T] {
	return FieldDefaultArrAlias[T]{len: 1, init: FieldDefaultBox[T]{
		v: x
	}}
}

fn make_fixed_alias_init[T](x T) FieldDefaultFixedAlias[T] {
	return FieldDefaultFixedAlias[T]{init: FieldDefaultBox[T]{
		v: x
	}}
}

fn make_inferred_default[T](x T) FieldDefaultInferred[T] {
	return FieldDefaultInferred{
		a: x
	}
}

fn make_inferred_both[T](x T) FieldDefaultInferred[T] {
	return FieldDefaultInferred{
		a: x
		b: x
	}
}

fn use_field_default_params[T](p FieldDefaultParams[T]) T {
	return p.v
}

fn call_params_both[T](x T) T {
	return use_field_default_params[T](a: 1, v: x)
}

fn call_params_default[T]() T {
	return use_field_default_params[T](a: 1)
}

fn test_generic_struct_field_defaults_valid_instantiations() {
	assert FieldDefaultBox[string]{}.v == 'a'
	assert (&FieldDefaultBox[string]{}).v == 'a'
	assert FieldDefaultBox[int]{
		v: 7
	}.v == 7
	assert FieldDefaultBox[int]{9}.v == 9
	base := FieldDefaultBox[int]{
		v: 11
	}
	copied := FieldDefaultBox[int]{
		...base
	}
	assert copied.v == 11
	assert read_field_default_box(base) == 11

	mut cap_arr := []FieldDefaultBox[int]{cap: 1}
	cap_arr << FieldDefaultBox[int]{
		v: 3
	}
	assert cap_arr[0].v == 3

	init_arr := []FieldDefaultBox[int]{len: 2, init: FieldDefaultBox[int]{
		v: index + 1
	}}
	assert init_arr[0].v == 1
	assert init_arr[1].v == 2

	fixed_arr := [2]FieldDefaultBox[int]{init: FieldDefaultBox[int]{
		v: 5
	}}
	assert fixed_arr[0].v == 5
	assert fixed_arr[1].v == 5

	outer := FieldDefaultOuter{
		b: FieldDefaultBox[int]{
			v: 13
		}
	}
	assert outer.b.v == 13
	assert FieldDefaultWrap[string]{}.b.v == 'a'
	assert FieldDefaultWrapInit[string]{}.b.v == 'a'

	p1 := FieldDefaultPair[string, int]{}
	assert p1.a == 'x'
	assert p1.b == 1
	p2 := FieldDefaultPair[int, int]{
		a: 4
	}
	assert p2.a == 4
	assert p2.b == 1

	assert FieldDefaultInferred{
		a: 'hi'
	}.b == 'a'

	// Embedded generic struct: promoted field, spread, update, positional, nested, generic
	e1 := FieldDefaultEmbedOuter{
		v: 17
		x: 2
	}
	e2 := FieldDefaultEmbedOuter{
		...e1
	}
	e3 := FieldDefaultEmbedOuter{
		...e1
		x: 3
	}
	assert e2.v == 17 && e2.x == 2
	assert e3.v == 17 && e3.x == 3
	e_pos := FieldDefaultEmbedOnly{FieldDefaultBox[int]{
		v: 5
	}}
	assert e_pos.v == 5
	ge := FieldDefaultGenericEmbed[int]{
		v: 5
		x: 1
	}
	ge2 := clone_generic_embed[int](ge)
	assert ge2.v == 5 && ge2.x == 9
	t1 := FieldDefaultTop{
		v: 8
	}
	t2 := FieldDefaultTop{
		...t1
	}
	assert t2.v == 8

	mut m := map[string]FieldDefaultBox[int]{}
	assert map_or_default[int](m, 5).v == 5
	assert map_if_guard[int](m, 6) == 6
	map_assign_val[int](mut m, 21)
	assert map_if_guard[int](m, 0) == 21
	found := m['k'] or {
		FieldDefaultBox[int]{
			v: 0
		}
	}
	assert found.v == 21
	missing := m['missing'] or {
		FieldDefaultBox[int]{
			v: 99
		}
	}
	assert missing.v == 99

	assert make_field_default_sum[string]() is FieldDefaultBox[string]
	assert make_field_default_sum_second[int]() is int
	assert make_alias_cap[int](1)[0].v == 1
	assert make_alias_init[int](2)[0].v == 2
	assert make_fixed_alias_init[int](3)[0].v == 3
	assert make_inferred_default[string]('ok').b == 'a'
	assert make_inferred_both[int](4).b == 4
	assert call_params_both[int](2) == 2
	assert call_params_default[string]() == 'a'

	assert make_field_default_box[string]().v == 'a'
	assert FieldDefaultCastBox[int]{}.v == 42
	assert FieldDefaultCastBox[f64]{}.v == 42.0
	assert FieldDefaultNameBox[string]{}.v == 'string'
}
