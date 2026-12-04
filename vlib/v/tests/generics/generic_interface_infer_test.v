struct Struct[T] {
	value int
	x     T
}

fn (s Struct[T]) method() T {
	return s.x + s.x
}

interface Interface[T] {
	method() T
}

fn test_infer_generic_interface() {
	s := Struct[u32]{7, 5}
	println(s)
	i := Interface[u32](s)
	println(i)
	assert i.method() == 10
}

// Regression test for #19618.
// Generic interface inference should bind nested generic struct arguments.

interface MyInterface[T] {
	is_good(a T) bool
}

struct MyStruct[T] {}

struct Opt[T] {
	x ?T
}

fn (_ MyStruct[T]) is_good(a Opt[T]) bool {
	if _ := a.x {
		return true
	}
	return false
}

fn check[T](a MyInterface[T], b T) bool {
	return a.is_good(b)
}

fn test_generic_interface_infers_nested_generic_struct_argument() {
	a := MyStruct[int]{}
	b := Opt[int]{
		x: 6
	}
	assert check(a, b)
}

struct Metadata {}

struct TagOrText {}

pub interface Layout[R] {
	render(content []R) string
}

struct DefaultLayout {
}

pub fn (self DefaultLayout) to_layout() Layout[TagOrText] {
	return self
}

pub fn (self DefaultLayout) render(content []TagOrText) string {
	return 'Hello world'
}

fn test_generic_interface_array_type_infer() {
	ret := DefaultLayout{}.to_layout().render([])
	println(ret)
	assert ret == 'Hello world'
}

// Test for issue #25478
// Using the same generic interface with different type parameters in a function
// should correctly resolve the return types of interface methods.

interface Bug[T] {
	buggy() T
}

struct StringBug implements Bug[string] {
	value string
}

fn (s StringBug) buggy() string {
	return s.value
}

struct StringArrayBug implements Bug[[]string] {
	values []string
}

fn (s StringArrayBug) buggy() []string {
	return s.values
}

fn list(items Bug[[]string], selected Bug[string], generator fn (arg string, selected bool) string) []string {
	value := items.buggy() // should be []string
	children := value.map(generator(it, it == selected.buggy()))
	return children
}

fn test_generic_interface_with_different_type_params() {
	items := StringArrayBug{
		values: ['Hello', 'Hola']
	}
	selected := StringBug{
		value: 'Hola'
	}
	result := list(items, selected, fn (arg string, is_selected bool) string {
		if is_selected {
			return '--${arg}'
		}
		return arg
	})
	assert result.len == 2
	assert result[0] == 'Hello'
	assert result[1] == '--Hola'
}

fn test_generic_interface_method_return_types() {
	items := StringArrayBug{
		values: ['a', 'b', 'c']
	}
	selected := StringBug{
		value: 'b'
	}

	// Verify return types are correctly resolved
	arr := items.buggy()
	assert arr.len == 3
	assert arr[0] == 'a'

	str := selected.buggy()
	assert str == 'b'
}

// Regression test for #24060.
// Explicit `implements Interface[Concrete]` should not force generic inference.

struct System[T] {
mut:
	data T
}

interface Transaction[T] {
mut:
	run(mut system System[T])
}

struct Data {
mut:
	dummy string
}

struct CreateDocumentTransaction implements Transaction[Data] {}

fn (mut txn CreateDocumentTransaction) run(mut system System[Data]) {
	system.data.dummy = 'updated'
}

fn apply_transaction(mut system System[Data], mut transaction Transaction[Data]) {
	transaction.run(mut system)
}

fn test_generic_interface_implemented_with_concrete_type() {
	mut system := System[Data]{
		data: Data{
			dummy: 'initial'
		}
	}
	mut transaction := CreateDocumentTransaction{}
	apply_transaction(mut system, mut transaction)
	assert system.data.dummy == 'updated'
}
