module eval

import v.parser

fn test_runtime_generic_explicit_and_nested_type_arguments() ! {
	mut e := create()
	e.run_text('
fn width[T]() int { return sizeof(T) }
fn forwarded[T](value T) int { return width[T]() }
fn recursive[T](value T, depth int) int {
	if depth == 0 { return width[T]() }
	return recursive[T](value, depth - 1)
}
fn main() {
	println(width[u16]())
	println(forwarded[u8](u8(7)))
	println(recursive[u32](u32(9), 3))
}
')!
	assert e.stdout() == '2\n1\n4\n'
}

fn test_runtime_generic_inference_preserves_argument_types() ! {
	mut e := create()
	e.run_text('
fn width[T](value T) int { return sizeof(T) }
fn element_width[T](values []T) int { return sizeof(T) }
fn value_width[K, V](values map[K]V) int { return sizeof(V) }
fn main() {
	println(width(u16(7)))
	println(element_width([u8(1), u8(2)]))
	values := map[string]u32{"answer": u32(7)}
	println(value_width(values))
}
')!
	assert e.stdout() == '2\n1\n4\n'
}

fn test_runtime_generic_zero_values_and_type_conditions() ! {
	mut e := create()
	e.run_text('
fn zeroes[T]() []T { return []T{len: 2} }
fn category[T](value T) string {
	$if T is u8 { return "byte" }
	$else $if T is string { return "text" }
	$else { return "other" }
}
fn main() {
	println(zeroes[string]()[0] == "")
	println(zeroes[int]()[1])
	println(category(u8(7)))
	println(category("hello"))
	println(category(u32(7)))
}
')!
	assert e.stdout() == 'true\n0\nbyte\ntext\nother\n'
}

fn test_runtime_generic_struct_fields_defaults_and_methods() ! {
	mut e := create()
	e.run_text('
struct Box[T] {
	value T
	items []T = []T{len: 2}
}
fn (box Box[T]) width() int { return sizeof(T) }
fn (box Box[T]) combined_width[U](value U) int { return sizeof(T) + sizeof(U) }
fn make_box[T](value T) Box[T] { return Box[T]{value: value} }
fn main() {
	box := make_box[u16](u16(7))
	println(box.width())
	println(box.value)
	println(box.items[1])
	println(box.combined_width[u8](u8(7)))
	println(box.combined_width(u8(7)))
	nested := Box[Box[string]]{}
	println(nested.value.value == "")
	println(nested.value.items[0] == "")
}
')!
	assert e.stdout() == '2\n7\n0\n3\n3\ntrue\ntrue\n'
}

fn test_runtime_generic_aliases_and_recursive_pointer_fields() ! {
	mut e := create()
	e.run_text('
type Items[T] = []T
struct Link[T] {
	value T
	next &Link[T] = unsafe { nil }
}
fn (link Link[T]) width() int { return sizeof(T) }
fn empty_items[T]() Items[T] { return []T{len: 1} }
fn main() {
	println(empty_items[string]()[0] == "")
	link := Link[u16]{}
	println(link.width())
	println(link.next == unsafe { nil })
}
')!
	assert e.stdout() == 'true\n2\ntrue\n'
}

fn test_runtime_generic_imported_struct_and_method() ! {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('kinds/kinds.v', '
module kinds
pub struct Item { pub: value u32 }
pub enum Kind as u8 { on = 7 }
')
	p.parse_text('boxes/boxes.v', '
module boxes
pub struct Box[T] {
pub:
	value T
}
pub fn make[T](value T) Box[T] { return Box[T]{value: value} }
pub fn (box Box[T]) width() int { return sizeof(T) }
pub fn width[T]() int { return sizeof(T) }
pub fn echo[T](value T) T { return value }
')
	p.parse_text('makers/makers.v', '
module makers
import boxes
import kinds as private_kind
pub fn make() boxes.Box[private_kind.Item] {
	return boxes.Box[private_kind.Item]{}
}
')
	a := p.parse_text('main.v', '
import boxes
import kinds as k
import makers
fn main() {
	box := boxes.make[u16](u16(5))
	println(box.width())
	println(box.value)
	println(boxes.Box[string]{}.value == "")
	println(boxes.width[k.Item]())
	println(boxes.Box[k.Item]{}.width())
	println(int(boxes.echo[k.Kind](.on)))
	println(makers.make().width())
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
	assert e.stdout() == '2\n5\ntrue\n4\n4\n7\n4\n'
}

fn test_runtime_generic_arguments_use_specialized_enum_types() ! {
	mut e := create()
	e.run_text('
enum First { on = 2 }
enum Second { on = 20 }
struct Holder {}
fn identity[T](value T) T { return value }
fn choose[T](first T, second T) T { return second }
fn (holder Holder) pick[T](value T) T { return value }
fn main() {
	println(int(identity[First](.on)))
	println(int(choose(First.on, .on)))
	println(int(Holder{}.pick[First](.on)))
	local := fn [T](value T) T { return value }
	println(int(local[First](.on)))
}
')!
	assert e.stdout() == '2\n2\n2\n2\n'
}

fn test_runtime_generic_closures_retain_type_bindings() ! {
	mut e := create()
	e.run_text('
fn identity[T](value T) T { return value }
fn callback(value int) int { return 100 }
fn make[T](value T) fn () int {
	return fn [value] [T]() int { return sizeof(T) + int(value) }
}
fn returned_identity[T]() fn (T) T {
	return fn [T](value T) T { return value }
}
fn wrap[T](value T) T {
	callback := fn [value] [T]() T { return identity[T](value) }
	return callback[T]()
}
fn invoke[T](call fn () int, ignored T) int { return call() }
fn main() {
	a := make[u8](u8(1))
	b := make[u16](u16(2))
	println(a())
	println(b())
	println(a())
	println(invoke(a, "different caller binding"))
	println(wrap[u8](u8(7)))
	println(wrap[string]("ok"))
	identity := returned_identity[u16]()
	value := identity(u16(7))
	println(sizeof(value))
}
')!
	assert e.stdout() == '2\n4\n2\n2\n7\nok\n2\n'
}
