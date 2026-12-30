// vfmt off
// (v fmt removes the parentheses around a name)
import time

#include "@DIR/c_struct_capitalized_fn_field_test.h"

@[typedef]
struct C.CapitalizedFnField {
	Run fn (i32) i32
}

fn twice(n i32) i32 {
	return n * 2
}

// `(value).Name(arg)` calls the field. `(module).Name(arg)` is a cast.
fn test_call_of_capitalized_fn_field() {
	table := C.CapitalizedFnField{
		Run: twice
	}
	assert (table).Run(4) == 8
	assert (&table).Run(5) == 10
	pointer := &table
	assert (pointer).Run(6) == 12
	assert (time).Duration(7) == time.Duration(7)
}
