// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global (
	sum_variant_clones int
	sum_variant_frees  int
)

// SumVariantVal owns a heap int, freed by its own `free()` and copied by its own `clone()`.
struct SumVariantVal {
mut:
	p &int = unsafe { nil }
}

fn (mut v SumVariantVal) free() {
	if !isnil(v.p) {
		unsafe {
			free(v.p)
			sum_variant_frees++
		}
		v.p = unsafe { nil }
	}
}

fn (v SumVariantVal) clone() SumVariantVal {
	unsafe { sum_variant_clones++ }
	return SumVariantVal{
		p: &int{*v.p}
	}
}

interface SumVariantPlan {
	name() string
}

// SumVariantSub holds an interface without `clone()`, so it cannot be cloned itself.
struct SumVariantSub {
	plan SumVariantPlan
}

struct SumVariantGen {}

type SumVariantSpec = SumVariantGen | SumVariantVal

type SumVariantData = SumVariantSub | SumVariantVal | bool

struct SumVariantOut {
	op   string
	data SumVariantData
}

fn (g SumVariantGen) compile() !SumVariantOut {
	return SumVariantOut{
		data: true
	}
}

fn (e SumVariantVal) compile() !SumVariantOut {
	return SumVariantOut{
		op:   'VALUE ${*e.p}'
		data: e
	}
}

fn (s SumVariantSpec) compile() !SumVariantOut {
	match s {
		SumVariantVal, SumVariantGen { return s.compile()! }
	}
}

fn compile_sum_variant_twice() int {
	s := SumVariantSpec(SumVariantVal{
		p: &int{42}
	})
	for _ in 0 .. 2 {
		o := s.compile() or { panic(err) }
		assert o.op == 'VALUE 42'
		assert o.data is SumVariantVal
	}
	return *(s as SumVariantVal).p
}

// Storing a value in a sum clones it with its own `clone()`, even when another
// variant of that sum cannot be cloned.
fn test_sum_with_uncloneable_variant_clones_stored_value() {
	unsafe {
		sum_variant_clones = 0
		sum_variant_frees = 0
	}
	assert compile_sum_variant_twice() == 42
	assert unsafe { sum_variant_clones } == 2
	assert unsafe { sum_variant_frees } == 3
}

struct SumVariantText {
	text string
}

type SumVariantTextData = SumVariantSub | SumVariantText

struct SumVariantTextOut {
	data SumVariantTextData
}

fn wrap_sum_variant_text(t SumVariantText) SumVariantTextOut {
	return SumVariantTextOut{
		data: t
	}
}

fn wrap_sum_variant_text_twice() string {
	t := SumVariantText{
		text: 'text'.repeat(3)
	}
	for _ in 0 .. 2 {
		o := wrap_sum_variant_text(t)
		assert o.data is SumVariantText
		if o.data is SumVariantText {
			assert o.data.text == 'texttexttext'
			assert o.data.text.str != t.text.str
		}
	}
	return t.text.clone()
}

// A variant without a `clone()` of its own is cloned field by field, even when
// another variant of the sum cannot be cloned.
fn test_sum_with_uncloneable_variant_clones_plain_variant() {
	assert wrap_sum_variant_text_twice() == 'texttexttext'
}

fn return_sum_variant_val(v SumVariantVal) SumVariantVal {
	return v
}

fn return_sum_variant_val_twice() int {
	v := SumVariantVal{
		p: &int{7}
	}
	for _ in 0 .. 2 {
		copy := return_sum_variant_val(v)
		assert *copy.p == 7
	}
	return *v.p
}

// Returning a by-value parameter whose type has its own `free()` and `clone()`
// gives the caller a clone, rather than a second owner of the argument's storage.
fn test_returned_param_with_custom_free_is_cloned() {
	unsafe {
		sum_variant_clones = 0
		sum_variant_frees = 0
	}
	assert return_sum_variant_val_twice() == 7
	assert unsafe { sum_variant_clones } == 2
	assert unsafe { sum_variant_frees } == 3
}
