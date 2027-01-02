@[attribute]
struct IsBar {}

struct Bar {
	sub int
	cb  fn () int = unsafe { nil }
}

fn (b Bar) get_bar() Bar {
	return b
}

fn ret42() int {
	return 42
}

type MyArr = []int

fn (a MyArr) count() string {
	return 'hi'
}

struct AliasArrHolder {
	arr MyArr
}

struct SliceHolder {
	s   string
	arr []int
	fix [4]int
}

struct OptHolder {
	b ?Bar
}

struct AttrHolder {
	a int
	b Bar @[IsBar]
}

type NumOrBar = int | Bar

struct SumHolder {
	v NumOrBar
}

struct ChainHolder {
	a   int
	b   Bar
	arr []Bar
	s   string
}

struct MethodShadowFoo {
	a int
}

fn (f MethodShadowFoo) m1() int {
	return f.a
}

fn test_comptime_field_slice_members() {
	h := SliceHolder{
		s:   'hello'
		arr: [1, 2, 3, 4]
		fix: [10, 20, 30, 40]!
	}
	$for f in SliceHolder.fields {
		$if f.typ is string {
			assert h.$(f.name)[0..2].len == 2
			assert h.$(f.name)[0..2].to_upper() == 'HE'
		}
		$if f.typ is []int {
			assert h.$(f.name)[0..2].len == 2
			assert h.$(f.name)[0..2].contains(2)
		}
		$if f.typ is [4]int {
			assert h.$(f.name)[0..2].len == 2
			assert h.$(f.name)[0..2].contains(20)
		}
	}
}

fn test_comptime_field_inline_if_and_match_guards() {
	oh := OptHolder{
		b: Bar{
			sub: 5
		}
	}
	$for f in OptHolder.fields {
		x := if oh.$(f.name) != none { oh.$(f.name).sub } else { 0 }
		assert x == 5
	}
	ah := AttrHolder{
		a: 1
		b: Bar{
			sub: 7
		}
	}
	mut attr_hits := 0
	mut comptime_if_total := 0
	$for f in AttrHolder.fields {
		x := if f.attributes.any(it.name == 'IsBar') { ah.$(f.name).sub } else { 0 }
		if f.name == 'b' {
			assert x == 7
			attr_hits++
		}
		y := $if f.typ is Bar { ah.$(f.name).sub } $else { 0 }
		comptime_if_total += y
	}
	assert attr_hits == 1
	assert comptime_if_total == 7
	sh := SumHolder{
		v: Bar{
			sub: 9
		}
	}
	$for f in SumHolder.fields {
		val := match sh.$(f.name) {
			Bar { sh.$(f.name).sub }
			else { 0 }
		}
		assert val == 9
		nested := unsafe {
			match sh.$(f.name) {
				Bar { sh.$(f.name).sub }
				else { 0 }
			}
		}
		assert nested == 9
	}
}

fn test_comptime_field_fn_field_and_chained_calls() {
	ch := ChainHolder{
		a:   1
		b:   Bar{
			sub: 2
			cb:  ret42
		}
		arr: [Bar{
			sub: 3
		}]
		s:   'hi'
	}
	$for f in ChainHolder.fields {
		assert ch.$(f.name).str().len > 0
		$if f.typ is Bar {
			assert ch.$(f.name).cb() == 42
			assert ch.$(f.name).get_bar().sub == 2
		}
		$if f.typ is []Bar {
			assert ch.$(f.name).clone().len == 1
			assert ch.$(f.name).first().sub == 3
		}
		$if f.typ is string {
			assert ch.$(f.name).to_upper().len == 2
		}
	}
	al := AliasArrHolder{
		arr: MyArr([1, 2])
	}
	$for f in AliasArrHolder.fields {
		assert al.$(f.name).count().to_upper() == 'HI'
	}
}

fn test_comptime_outer_method_inside_shadowed_method_fields_loop() {
	foo := MethodShadowFoo{42}
	mut calls := 0
	$for m in MethodShadowFoo.methods {
		$for method in MethodShadowFoo.fields {
			assert foo.$m() == 42
			assert foo.$(method.name) == 42
			calls++
		}
	}
	assert calls == 1
}
