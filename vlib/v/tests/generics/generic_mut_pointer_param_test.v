module main

struct Decoder {}

pub fn decode[T](mut result T) ! {
	mut decoder := Decoder{}
	decoder.decode_value(mut result)!
}

fn (mut decoder Decoder) decode_value[T](mut val T) ! {
	$if T.indirections != 0 {
		unsafe {
			*val = 2
		}
	} $else {
		unsafe {
			*val = 1
		}
	}
}

fn test_generic_mut_pointer_param() {
	mut value := 0
	mut result := &value
	decode[&int](mut result)!
	assert value == 2
}

struct RecursivePointerDecoder {}

struct StructTypePointer[T] {
mut:
	val &T
}

fn decode_recursive_pointer[T]() !T {
	mut decoder := RecursivePointerDecoder{}
	mut result := T{}
	decoder.decode_value(mut result)!
	return result
}

fn (mut decoder RecursivePointerDecoder) decode_value[T](mut val T) ! {
	$if T.indirections != 0 {
		unsafe {
			*val = 2
		}
	} $else $if T is $struct {
		decode_value(mut val.val)!
	}
}

// Keep the recursive specialization in the generated C for this compile-only case.
@[markused]
fn compile_generic_recursive_self_method_call() ! {
	assert *decode_recursive_pointer[StructTypePointer[int]]()!.val == 2
}
