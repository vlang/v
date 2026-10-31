struct Encoder {}

struct Writer {}

struct ComptimeTypeofIdxInner {
	x int
}

struct ComptimeTypeofIdxOuter {
mut:
	inner &ComptimeTypeofIdxInner = unsafe { nil }
}

struct StructType[T] {
mut:
	val  &T
	val2 T
}

fn (e &Encoder) encode_struct[U](val U, mut wr Writer) ! {
	$for field in U.fields {
		if field.indirections == 1 {
			assert field.indirections == 1
			value := val.$(field.name)
			$if field.indirections == 1 {
				assert *value == 'ads'
			} $else {
				assert false
			}
		} else {
			assert field.name == 'val2'
		}
	}
}

fn test_indirection_checking() {
	e := Encoder{}
	mut sb := Writer{}
	mut string_pointer := 'ads'
	e.encode_struct(StructType[string]{ val: &string_pointer }, mut sb)!
}

fn allocate_comptime_typeof_idx_ptrs[T](mut s T) {
	$for f in T.fields {
		$if f.indirections == 1 {
			s.$(f.name) = &typeof(s.$(f.name)).idx
			{
			}
		}
	}
}

@[unsafe]
fn test_comptime_typeof_idx_struct_init() {
	mut outer := ComptimeTypeofIdxOuter{}
	allocate_comptime_typeof_idx_ptrs(mut outer)
	assert outer.inner != unsafe { nil }
	assert outer.inner.x == 0
}

struct StructTypePointer[T] {
mut:
	val &T
}

// encode_value checks that a non-nil pointer field selects the indirect branch.
pub fn (e &Encoder) encode_value[T](val T, mut wr Writer) ! {
	assert e.encode_non_nil_struct[T](val, 1, mut wr)! == 'a'
}

fn (e &Encoder) encode_non_nil_struct[U](val U, level int, mut wr Writer) !string {
	$for field in U.fields {
		if val.$(field.name) != unsafe { nil } {
			$if field.indirections > 0 {
				assert field.indirections == 1
				return 'a'
			} $else {
				return 'b'
			}
		}
	}
	return 'z'
}

fn test_check() {
	e := Encoder{}
	mut sb := Writer{}

	mut string_initialized_with_reference := 'ads'
	e.encode_value(StructTypePointer[string]{ val: &string_initialized_with_reference }, mut sb) or {}
}

fn count_muls[T](val T) int {
	mut nr_muls := 0
	dump(T.indirections)
	dump(typeof(val).indirections)
	$if (int(typeof(val).idx) >> 16) &0xff == 0 {
		assert T.indirections == 0
	} $else {
		nr_muls = (int(typeof(val).idx) >> 16) & 0xff
	}
	assert nr_muls == T.indirections
	$if T.indirections > 0 {
		nr_muls = (int(typeof(val).idx) >> 16) & 0xff
	}
	assert nr_muls == T.indirections
	$if T.indirections != 0 {
		nr_muls = (int(typeof(val).idx) >> 16) & 0xff
	}
	assert nr_muls == T.indirections
	return nr_muls
}

fn test_comptime_generic_pointer_depth() {
	val := ''
	pval := &val
	ppval := &pval
	assert count_muls(val) == 0
	assert count_muls(pval) == 1
	assert count_muls(ppval) == 2
}

fn encode[T](values T) string {
	$if T is $pointer {
		if voidptr(values) == unsafe { nil } {
			return 'nil'
		}
		return encode_pointer_struct(values)
	}
	return 'other'
}

fn encode_pointer_struct[T](values T) string {
	$for field in T.fields {
		dump('${field.name}') // works `name`
		mut val := values.$(field.name) // C error `root`
		dump('${val}')
	}
	return 'struct'
}

struct Node {
	name     string
	children []&Node
}

fn test_comptime_pointer_field_access() {
	assert encode('string') == 'other'
	assert encode(&Node(unsafe { nil })) == 'nil'
	assert encode(&Node{ name: 'root' }) == 'struct'
}

// `$zero` of a pointer type is a typed `nil`, so a generic call infers the pointer
// type from it (not `voidptr`), and a generic can recurse over `pointee_type`.

fn new_pointer_to[T](value T) &T {
	mut ptr := unsafe { &T(vcalloc(int(sizeof(T)))) }
	unsafe {
		*ptr = value
	}
	return ptr
}

fn make_pointer[P](_ P) P {
	$if P.indirections == 1 {
		mut inner := $new(P.pointee_type)
		unsafe {
			*inner = 42
		}
		return inner
	} $else {
		return new_pointer_to(make_pointer($zero(P.pointee_type)))
	}
}

fn test_generic_recursion_over_pointer_depth() {
	two := make_pointer(&&int(unsafe { nil }))
	assert **two == 42
	five := make_pointer(&&&&&int(unsafe { nil }))
	assert *****five == 42
}

pub struct Association {
	price       string
	association &Association = unsafe { nil }
}

// needed to check the condition for #20400
fn myprintln(s string) string {
	println('---------> ${s}')
	return s
}

fn encode_struct[U](a U) {
	mut c := 0
	$for field in U.fields {
		$if field.name == 'association' {
			x := myprintln(ptr_str(a.$(field.name)))
			println(field.name)
			c += 1
			assert ptr_str(a.$(field.name)) == '0'
		} $else {
			println(field.name)
			c += 1
			assert ptr_str(a.$(field.name)) != '0'
		}
		x := myprintln(ptr_str(a.$(field.name)))
		if field.name == 'association' {
			dump(x)
			assert x == '0'
		}
	}
	dump(c)
	assert c == 2
}

fn test_comptime_pointer_field_selector_nil() {
	a := Association{}

	assert ptr_str(a.price) != '0'
	assert ptr_str(a.association) == '0'
	encode_struct(a)
}

struct APrice {}

struct PricedAssociation {
	association &PricedAssociation = unsafe { nil }
	price       APrice
}

fn get_value_from_ref[T](val &T) T {
	return *val
}

fn (e &Encoder) encode_association[U](val U, mut wr Writer) ! {
	$for field in U.fields {
		$if field.typ is &PricedAssociation {
			assert get_value_from_ref(val.$(field.name)) == PricedAssociation{
				association: unsafe { nil }
				price:       APrice{}
			}
		}
	}
}

fn test_comptime_pointer_selector_by_type() {
	e := Encoder{}
	mut sb := Writer{}

	value := PricedAssociation{
		association: &PricedAssociation{
			price: APrice{}
		}
		price:       APrice{}
	}

	assert get_value_from_ref(&PricedAssociation{
		price: APrice{}
	}) == PricedAssociation{
		association: unsafe { nil }
		price:       APrice{}
	}

	e.encode_association(value, mut sb)!
}
