@[comptime]
fn word(bits int) type {
	if bits == 32 {
		return u32
	}
	return u64
}

const width = 16 * 2

type Word = $comptime(word(width))

struct Packet {
	data $comptime(word(64))
}

fn widen(x $comptime(word(width))) $comptime(word(width * 2)) {
	return u64(x)
}

fn test_comptime_type_annotations() {
	assert sizeof(Word) == 4
	p := Packet{ data: widen(u32(42)) }
	assert p.data == 42
	assert typeof(p.data).name == 'u64'
	assert typeof(widen(u32(1))).name == 'u64'
}

@[comptime]
fn packet_type() type {
	return Packet
}

struct Message {
	packet $comptime(packet_type())
}

fn test_comptime_named_type() {
	m := Message{ packet: Packet{ data: 17 } }
	assert m.packet.data == 17
}

@[comptime]
fn choose_word[T](wide bool) type {
	return if wide { word(64) } else { T }
}

type Small = $comptime(choose_word[u16](false))
type Large = $comptime(choose_word[u16](true))

fn test_comptime_type_arguments_and_nested_calls() {
	assert sizeof(Small) == 2
	assert sizeof(Large) == 8
}

fn check_text(text string) {
	assert text == 'ok'
}

fn check_generic_value[T](value T) {
	$if value is string {
		check_text(value)
	} $else {
		assert value == 42
	}
}

fn test_type_requests_preserve_runtime_generic_branches() {
	check_generic_value(42)
	check_generic_value('ok')
}

@[comptime]
fn point_type() type {
	return struct { x int }
}

@[comptime]
fn labeled_type() type { return typeof(struct { label string }{}) }

@[comptime]
fn record_type(names []string) type {
	mut s := $struct()
	for name in names {
		s.add_field(name, int)
	}
	s.add_field('label', string)
	return s
}

type Point = $comptime(point_type())
type Labeled = $comptime(labeled_type())
type Pair = $comptime(record_type(['left', 'right']))
type Single = $comptime(record_type(['count']))

fn test_comptime_struct_types() {
	p := Point{ x: 20 }
	l := Labeled{ label: 'sum' }
	pair := Pair{ left: p.x, right: 22, label: l.label }
	single := Single{ count: pair.left + pair.right, label: pair.label }
	assert single.count == 42
	assert single.label == 'sum'
	assert sizeof(Pair) == sizeof(Single) + sizeof(int)
}

@[comptime]
fn column_type[T](n int) type {
	mut s := $struct()
	for i in 0 .. n {
		s.add_field('c_${i}', T)
	}
	return s
}

@[comptime]
fn table_type() type {
	mut s := $struct()
	s.add_field('item', column_type[u16](2))
	return s
}

type GeneratedTable = $comptime(table_type())

fn test_nested_generated_fields() {
	r := GeneratedTable{}
	assert r.item.c_0 == 0
	assert sizeof(r.item.c_1) == 2
}

@[comptime]
fn collection_type[A, B]() type {
	return struct {
		items []B
		keys map[string]A
	}
}

type Collection = $comptime(collection_type[u16, string]())

fn test_generic_anonymous_return_substitutes_container_fields() {
	c := Collection{
		items: ['ok']
		keys:  {
			'val': u16(23)
		}
	}
	assert c.items[0] == 'ok'
	assert c.keys['val'] == 23
}

@[comptime]
fn wrapped_type[T]() type {
	return typeof(struct { value T }{})
}

type WrappedByte = $comptime(wrapped_type[u8]())

fn test_generic_anonymous_typeof_return() {
	w := WrappedByte{ value: u8(23) }
	assert sizeof(WrappedByte) == 1
	assert w.value == 23
}
