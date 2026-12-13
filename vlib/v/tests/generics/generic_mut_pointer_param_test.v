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

// `mut app.field` for a reference field passes the stored pointer to a `mut`
// struct parameter; a value field passes its address. Both must reach the same
// object in a specialized generic call as in an ordinary one.
struct Box[T] {
mut:
	name string
	val  T
}

struct Plain {
mut:
	name string
}

struct App {
mut:
	boxed &Box[int]
	value Box[int]
	plain &Plain
	boxes []&Box[int]
}

fn rename[T](mut b Box[T], name string) string {
	old := b.name
	b.name = name
	return old
}

fn rename_plain[T](mut p Plain, name T) string {
	old := p.name
	p.name = '${name}'
	return old
}

fn rename_int(mut b Box[int], name string) string {
	old := b.name
	b.name = name
	return old
}

fn replace_slot[T](mut slot &Box[T], name string) {
	slot = &Box[T]{
		name: name
	}
}

fn new_app() App {
	return App{
		boxed: &Box[int]{
			name: 'boxed'
		}
		value: Box[int]{
			name: 'value'
		}
		plain: &Plain{
			name: 'plain'
		}
		boxes: [&Box[int]{
			name: 'first'
		}]
	}
}

fn test_reference_field_of_heap_struct() {
	mut app := &App{
		...new_app()
	}
	assert rename(mut app.boxed, 'generic') == 'boxed'
	assert app.boxed.name == 'generic'
	assert rename_int(mut app.boxed, 'plain fn') == 'generic'
	assert app.boxed.name == 'plain fn'
	assert rename_plain(mut app.plain, 7) == 'plain'
	assert app.plain.name == '7'
}

fn test_reference_field_of_value_struct() {
	mut app := new_app()
	assert rename(mut app.boxed, 'generic') == 'boxed'
	assert app.boxed.name == 'generic'
}

fn test_value_field_is_passed_by_address() {
	mut app := new_app()
	assert rename(mut app.value, 'changed') == 'value'
	assert app.value.name == 'changed'
}

fn test_reference_array_element() {
	mut app := new_app()
	assert rename(mut app.boxes[0], 'element') == 'first'
	assert app.boxes[0].name == 'element'
}

fn test_mut_reference_parameter_still_receives_the_slot() {
	mut app := new_app()
	replace_slot(mut app.boxed, 'replaced')
	assert app.boxed.name == 'replaced'
}

struct Type[T] {
	value T
}

struct ContainerType[T] {
	typ &Type[T]
}

fn (instance &ContainerType[T]) contains(typ &Type[T]) bool {
	println(typ)
	if instance.typ == typ {
		return true
	} else {
		return false
	}
}

fn test_generic_fn_call_with_reference_argument() {
	con := ContainerType[int]{
		typ: &Type[int]{0}
	}
	ret := con.contains(con.typ)
	println(con)
	assert ret
}

struct MyStruct[T] {
mut:
	pos    int
	buffer []&T
}

fn (mut s MyStruct[T]) add(e &T) bool {
	s.buffer[0] = unsafe { e }
	return true
}

fn fill(mut s MyStruct[i64]) {
	s.add(unsafe { &i64(123) })
}

fn test_generics_call_with_reference_arg() {
	mut s := MyStruct[i64]{
		pos:    1
		buffer: unsafe { []&i64{len: 2} }
	}
	fill(mut s)
	println(s.pos)
	assert s.pos == 1
	println(s.buffer.len)
	assert s.buffer.len == 2
}

struct GenericCallback[T] {
	callback fn (T) T @[required]
}

fn (mut callback GenericCallback[T]) call_mut(value T) T {
	return callback.callback(value)
}

fn (callback &GenericCallback[T]) call_pointer(value T) T {
	return callback.callback(value)
}

fn test_generic_fn_field_calls_on_pointer_backed_receivers() {
	mut callback := GenericCallback[int]{
		callback: fn (value int) int {
			return value + 1
		}
	}
	assert callback.call_mut(1) == 2
	assert callback.call_pointer(2) == 3
}
