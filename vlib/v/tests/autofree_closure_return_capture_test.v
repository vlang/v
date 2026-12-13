// vtest vflags: -autofree
@[has_globals]
module main

__global (
	closure_val_clones int
	closure_val_frees  int
)

struct ClosureVal {
mut:
	s string
}

fn (mut v ClosureVal) free() {
	unsafe {
		closure_val_frees++
		v.s.free()
	}
}

fn (v ClosureVal) clone() ClosureVal {
	unsafe {
		closure_val_clones++
	}
	return ClosureVal{
		s: v.s.clone()
	}
}

struct ClosureHolder {
	val ClosureVal
}

fn read_closure_val(f fn () ClosureVal) string {
	x := f()
	return x.s.clone()
}

fn read_closure_string(f fn () string) string {
	x := f()
	return x.clone()
}

fn test_closure_returning_a_captured_value_returns_a_copy() {
	v := ClosureVal{
		s: 'abc'.repeat(2)
	}
	f := fn [v] () ClosureVal {
		return v
	}
	clones := closure_val_clones
	frees := closure_val_frees
	assert read_closure_val(f) == 'abcabc'
	assert read_closure_val(f) == 'abcabc'
	assert closure_val_clones - clones == 2
	assert closure_val_frees - frees == 2
}

fn test_closure_returning_a_captured_field_returns_a_copy() {
	h := ClosureHolder{
		val: ClosureVal{
			s: 'def'.repeat(2)
		}
	}
	f := fn [h] () ClosureVal {
		return h.val
	}
	g := fn [h] () string {
		return h.val.s
	}
	clones := closure_val_clones
	assert read_closure_val(f) == 'defdef'
	assert read_closure_val(f) == 'defdef'
	assert closure_val_clones - clones == 2
	assert read_closure_string(g) == 'defdef'
	assert read_closure_string(g) == 'defdef'
}

fn test_closure_returning_a_captured_string_returns_a_copy() {
	s := 'xyz'.repeat(2)
	f := fn [s] () string {
		return s
	}
	assert read_closure_string(f) == 'xyzxyz'
	assert read_closure_string(f) == 'xyzxyz'
}

fn test_closure_returning_a_new_value_does_not_clone_it() {
	s := 'new'.repeat(2)
	f := fn [s] () ClosureVal {
		return ClosureVal{
			s: s.clone()
		}
	}
	clones := closure_val_clones
	assert read_closure_val(f) == 'newnew'
	assert closure_val_clones == clones
}
