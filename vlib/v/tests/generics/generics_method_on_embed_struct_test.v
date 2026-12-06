// Context is the receiver shared by the dispatch and handler checks.
pub struct Context {}

pub fn (mut ctx Context) default_route() string {
	println('from Context')
	return 'from Context'
}

struct App {
	Context
}

struct Other {
	Context
}

pub fn (mut app Other) default_route() string {
	println('from Other')
	return 'from Other'
}

fn test_generic_call_dispatches_to_embedded_or_overridden_method() {
	mut app := &App{}
	ret1 := call_generic(mut app)
	assert ret1 == 'from Context'
	mut other := &Other{}
	ret2 := call_generic(mut other)
	assert ret2 == 'from Other'
}

fn call_generic[T](mut app T) string {
	return app.default_route()
}

pub type Handler[T] = fn (mut T) bool

struct Collector[T] {
mut:
	handlers []Handler[T]
}

pub fn (mut c Collector[T]) use(func Handler[T]) {
	c.handlers << func
}

fn handler(mut ctx Context) bool {
	println('from test_handler!')
	return true
}

pub struct MainStruct {
	Collector[Context]
}

fn test_generics_with_embed_generic_method_call() {
	mut s := MainStruct{}

	s.use(handler)

	assert s.handlers.len == 1
}

// A method of a generic struct that repeats the type parameter of its receiver,
// `fn (h Holder[T]) own[T]() T`, called through a struct that embeds
// `Holder[int]`: its `T` is the one of the embedded struct, as without the
// repeated `[T]`. V3 said `could not infer generic type T in call to own`.

struct Holder[T] {
	item T
}

fn (h Holder[T]) own[T]() T {
	return h.item
}

fn (h Holder[T]) plain() T {
	return h.item
}

struct IntHolder {
	Holder[int]
}

struct NameHolder {
	Holder[string]
	label string
}

fn test_a_method_with_its_own_type_parameter_through_an_embed() {
	h := IntHolder{
		Holder: Holder[int]{
			item: 4
		}
	}
	assert h.plain() == 4
	assert h.own() == 4
	n := NameHolder{
		Holder: Holder[string]{
			item: 'ana'
		}
		label:  'l'
	}
	assert n.own() == 'ana'
	assert n.own().len == 3
}

struct Base {
	i int
}

struct Base1 {
	Base
}

struct Base2 {
	Base
}

struct Struct1 {
	Base1
}

struct Struct1O {
	Struct1
}

struct Struct2 {
	Base2
}

struct Struct2O {
	Struct2
}

fn (b &Base) func[T]() T {
	t := T{
		i: b.i
	}
	if t.i == 0 {
	}
	return t
}

fn test_generic_fn_with_embedded_structs() {
	s1 := Struct1{}
	s2 := Struct2{}
	res1 := s1.func[Struct1O]()
	res2 := s2.func[Struct2O]()

	assert res1.i == 0
	assert res2.i == 0
}

struct Foo[T] {
	field T
}

struct Bar[T] {
	Foo[T]
}

struct Baz[T] {
	Bar[T]
}

struct OneLevelEmbed[T] {
	Foo[T]
}

fn test_one_level_generic_embed_field() {
	m := OneLevelEmbed[int]{}
	assert m.field == 0
}

struct MultiLevelEmbed[T] {
	Baz[T]
}

fn test_multi_level_generic_embed_field() {
	m := MultiLevelEmbed[int]{}
	assert m.field == 0
}

struct EmbeddedChoiceValue {
	value int
}

struct EmbeddedChoiceOther {
	other int
}

type EmbeddedChoice = EmbeddedChoiceOther | EmbeddedChoiceValue

fn embedded_choice_value(m MultiLevelEmbed[EmbeddedChoice]) int {
	if m.field is EmbeddedChoiceValue {
		return m.field.value
	}
	return 0
}

fn test_multi_level_generic_embed_smartcast() {
	m := MultiLevelEmbed[EmbeddedChoice]{ field: EmbeddedChoiceValue{ value: 42 } }
	assert embedded_choice_value(m) == 42
}
