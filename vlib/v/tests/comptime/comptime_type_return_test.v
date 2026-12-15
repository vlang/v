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
