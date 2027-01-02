module jsonenc

import x.json2
import time
import math
import os
import rand
import strings
import viltrum.jsondoc

// Doc keeps views of unescaped strings, so keep s alive through the last use of the value.
fn json_input(s string) []u8 {
	return unsafe { s.str.vbytes(s.len) }
}

// The view is valid until the next write to out.
fn json_output(out []u8) string {
	return unsafe { reuse_data_as_string(out) }
}

struct RoundTrip {
mut:
	doc jsondoc.Doc
	out []u8
}

fn (mut t RoundTrip) round_trip(src string) ?string {
	root := t.doc.parse(json_input(src))?
	t.out.clear()
	t.out.ensure_cap(src.len)
	encode_into(mut t.out, root)
	return json_output(t.out)
}

// A document holds its own copy of every key and string: what it was read from may change
// or go away, and the values stay.
fn test_a_document_outlives_its_source() {
	src := r'{"plain":["text of more than sixteen bytes","","x"],"esc\u0061ped":"a\nb"}'
	mut b := src.bytes()
	mut d := jsondoc.Doc{}
	root := d.parse(b)?
	for i in 0 .. b.len {
		b[i] = `#`
	}
	mut out := []u8{}
	encode_into(mut out, root)
	assert out.bytestr() == r'{"plain":["text of more than sixteen bytes","","x"],"escaped":"a\nb"}'
}

fn write_float_doc(mut out []u8, f f64) {
	p := write_doc_float(mut out, unsafe { &u8(out.data) + out.len }, f)
	unsafe {
		out.len = int(p - &u8(out.data))
	}
}

// reorder reverses every array, then rotates it right by k (HttpArena's json profile):
// that is each side of the cut at k mod n reversed in place.
fn reorder(v jsondoc.Value, k i64) {
	match v.kind() {
		.array {
			n := v.len()
			for i in 0 .. n {
				reorder(v.at(i), k)
			}
			if n > 1 {
				r := int(k % i64(n))
				reverse(v, 0, r)
				reverse(v, r, n)
			}
		}
		.object {
			for i in 0 .. v.len() {
				reorder(v.value(i), k)
			}
		}
		else {}
	}
}

fn reverse(v jsondoc.Value, from int, to int) {
	mut i := from
	mut j := to - 1
	for i < j {
		assert v.swap(i, j)
		i++
		j--
	}
}

fn test_doc_round_trips_values_as_they_came() {
	mut t := RoundTrip{}
	assert t.round_trip('{"a":1,"b":[true,false,null],"c":"x","d":{},"e":[]}')? == '{"a":1,"b":[true,false,null],"c":"x","d":{},"e":[]}'
	assert t.round_trip(' [ 1 ,\t2 ,\r\n 3 ] ')? == '[1,2,3]'
	assert t.round_trip('[9007199254740991,-9007199254740991,0,-0,9223372036854775807,-9223372036854775808]')? == '[9007199254740991,-9007199254740991,0,0,9223372036854775807,-9223372036854775808]'
	assert t.round_trip('[0.30000000000000004,2.5E-3,1.255E+2,1.0,1e5]')? == '[0.30000000000000004,0.0025,125.5,1.0,100000.0]'
	assert t.round_trip('"x"')? == '"x"'
	// exponents (printed with two digits by glibc, three by msvcrt) and past i64, a float
	mut d := jsondoc.Doc{}
	back := t.round_trip('[-1.5e-7,18446744073709551616,5e-324]')?
	root := d.parse(json_input(back))?
	assert root.at(0).as_f64() == -1.5e-7
	assert root.at(1).kind() == .float
	assert root.at(1).as_f64() == 18446744073709551616.0
	assert root.at(2).as_f64() == 5e-324
}

// write_doc keeps 64 open arrays and objects on its own stack and recurses past that.
fn test_doc_writes_documents_deeper_than_its_stack() {
	mut t := RoundTrip{}
	mut s := ''
	for i in 0 .. 300 {
		s += if i % 2 == 0 { '[1,' } else { '{"a":[],"b":' }
	}
	s += '"x"'
	for i := 299; i >= 0; i-- {
		s += if i % 2 == 0 { ',{}]' } else { '}' }
	}
	assert t.round_trip(s)? == s
}

fn test_doc_decodes_strings() {
	mut t := RoundTrip{}
	assert t.round_trip(r'["Arena","\"\\\/\b\f\n\r\t","é价","🚀","\u0000"]')? == '["Arena","\\"\\\\/\\b\\f\\n\\r\\t","é价","🚀","\\u0000"]'
	assert t.round_trip(r'{"\\u0041":"\\u0041"}')? == r'{"\\u0041":"\\u0041"}'
	mut d := jsondoc.Doc{}
	root := d.parse(json_input('{"Name":1,"name":"\\u0041"}'))?
	assert root.len() == 2
	assert root.key(0) == 'Name'
	assert root.get('name')?.as_string() == 'A'
	assert root.get('NAME') == none
}

// string_node skips plain text eight bytes a turn, then goes byte by byte: an escape,
// a closing quote or a control byte must be seen at every offset, before and after an
// escape earlier in the same string.
fn test_doc_strings_at_every_offset() {
	mut d := jsondoc.Doc{}
	escapes := {
		r'\"':     '"'
		r'\\':     '\\'
		r'\t':     '\t'
		r'\u00e9': 'é'
	}
	padding := []u8{len: 19, init: `z`}
	mut src := []u8{cap: 32}
	mut expected := []u8{cap: 24}
	for lead in ['', r'\n']! {
		src.clear()
		src << json_input('["')
		src << json_input(lead)
		expected.clear()
		if lead != '' {
			expected << `\n`
		}
		for at in 0 .. 20 {
			// Keep the prefix and replace only the escape and trailing bytes.
			prefix_len := src.len
			decoded_len := expected.len
			z := padding[at..]
			for esc, want in escapes {
				src << json_input(esc)
				src << z
				src << json_input('"]')
				expected << json_input(want)
				expected << z
				got := d.parse(src) or { panic('refused ${json_output(src)}') }
				assert got.at(0).as_string() == json_output(expected)
				src.trim(prefix_len)
				expected.trim(decoded_len)
			}
			src << json_input('"]')
			plain := d.parse(src) or { panic('refused plain') }
			assert plain.at(0).as_string() == json_output(expected)
			src.trim(prefix_len)
			src << u8(1)
			src << z
			src << json_input('"]')
			if _ := d.parse(src) {
				assert false, 'took a control byte at ${at}'
			}
			src.trim(prefix_len)
			src << `a`
			expected << `a`
		}
	}
}

fn test_doc_refuses_what_is_not_json() {
	mut d := jsondoc.Doc{}
	for s in ['', ' ', '[1,]', '{"a":1,}', '[01]', '[1.]', '[.5]', '[1e]', '[-]', '[+1]', "['a']",
		'[NaN]', '[Infinity]', '{"a" 1}', '{1:1}', '[1 2]', '[1', '{"a":[1,2}', '["a\tb"]', r'["\x"]',
		r'["\u12"]', r'["\ud800"]', r'["\udc00"]', r'["\ud800A"]', '[tru]', '[1]x', '[1e999]',
		'[] []', '\xef\xbb\xbf[]', '/* c */ []']! {
		if _ := d.parse(json_input(s)) {
			assert false, 'took ${s}'
		}
	}
	deep := strings.repeat(`[`, 100000)
	if _ := d.parse(json_input(deep)) {
		assert false
	}
}

fn test_doc_reorders_arrays_by_k() {
	mut d := jsondoc.Doc{}
	src := '{"version":4,"tags":["a","b","c","d"],"orders":[{"uid":482913077,"lines":[1,2,3]},{"uid":731004512,"lines":[]}]}'
	root := d.parse(json_input(src))?
	reorder(root, 2)
	mut out := []u8{cap: src.len}
	encode_into(mut out, root)
	assert json_output(out) == '{"version":4,"tags":["b","a","d","c"],"orders":[{"uid":731004512,"lines":[]},{"uid":482913077,"lines":[2,1,3]}]}'
	root1 := d.parse(json_input('[1,2,3,4]'))?
	reorder(root1, 1)
	out.clear()
	encode_into(mut out, root1)
	assert json_output(out) == '[1,4,3,2]'
	// out of range, or not an array: nothing changes
	assert !root1.swap(0, 4)
	assert !root1.swap(-1, 0)
	assert !root1.at(0).swap(0, 0)
}

const doc_seeds = [
	r'{"a":[1,-2.5e-3,"xé🚀\n",{"b":null,"":[]}],"c":true,"d":false}',
	r'[[[{}]],0,-0,123456789012345678901,1E+2,"\"\\\/"]',
	'{"k":"v","n":[1,2,3,4,5,6,7,8,9]}',
]
const doc_tokens = ['[', ']', '{', '}', ',', ':', '"', '\\', '\\u', 'd83d', '-', '.', 'e', '0',
	'1e999', 'true', 'null', ' ', '\x00', '\xff']

// Use the same bounded generator as rand.intn for the small mutation ranges.
@[inline]
fn doc_draw(bound int) int {
	return int(rand.u32n(u32(bound)) or { panic(err) })
}

// Mutated documents: the parser must neither crash nor take what it cannot write back;
// what it takes is written as JSON it takes again and writes the same.
fn test_doc_fuzz() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x7])
	mut d := jsondoc.Doc{}
	mut d2 := jsondoc.Doc{}
	mut out := []u8{cap: 128}
	mut again := []u8{cap: 128}
	seeds := doc_seeds.map(json_input(it))
	tokens := doc_tokens.map(json_input(it))
	mut b := []u8{}
	for _ in 0 .. iters {
		b.clear()
		b << seeds[doc_draw(seeds.len)]
		for _ in 0 .. 1 + doc_draw(4) {
			pos := doc_draw(b.len + 1)
			match doc_draw(3) {
				0 {
					token := tokens[doc_draw(tokens.len)]
					b.insert(pos, token)
				}
				1 {
					if pos < b.len { b.delete(pos) }
				}
				else {
					if pos < b.len { b[pos] = u8(doc_draw(256)) }
				}
			}
		}
		root := d.parse(b) or { continue }
		out.clear()
		encode_into(mut out, root)
		root2 := d2.parse(out) or {
			assert false, 'wrote what it does not take: ${out.bytestr()}'
			continue
		}
		again.clear()
		encode_into(mut again, root2)
		assert again == out
	}
}

// The float paths (Clinger's and Eisel-Lemire's on reading, plain decimals and Grisu2
// on writing) against strtod, on decimals of up to 15 and of 16 to 20 digits at every
// scale the table covers and past it, and on doubles from random bits.
// On Linux only: msvcrt's printf and strtod, which the slow paths use, miss some
// roundings (599771929095915e2 is a tie strtod rounds the wrong way).
fn test_doc_floats_read_and_write_exactly() {
	$if !linux {
		return
	}
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x8])
	mut d := jsondoc.Doc{}
	mut out := []u8{}
	for n in 0 .. iters {
		mut f := 0.0
		if n % 3 != 2 {
			mut s := ''
			if n % 3 == 0 {
				digits := rand.u64n(1000000000000000) or { 0 }
				s = '${digits}e${(rand.intn(60) or { 0 }) - 30}'
			} else {
				// 16 to 20 significant digits, as 17-digit doubles are written
				hi := rand.u64n(10000000000) or { 0 } + 1
				lo := rand.u64n(1000000000) or { 0 }
				s = '${hi}${lo:09}${'0'.repeat(rand.intn(2) or { 0 })}e${(rand.intn(160) or { 0 }) - 90}'
				if n % 7 == 0 {
					s = '0.${s.replace('e', 'E')}'
				}
			}
			doc := d.parse('[${s}]'.bytes()) or { panic('not taken: ${s}') }
			f = doc.at(0).as_f64()
			assert math.f64_bits(f) == math.f64_bits(C.strtod(&char(s.str), unsafe { nil })), s
		} else {
			f = math.f64_from_bits(rand.u64())
			if math.is_nan(f) || math.is_inf(f, 0) {
				continue
			}
		}
		out.clear()
		out << `[`
		write_float_doc(mut out, f)
		out << `]`
		back := d.parse(out) or { panic('wrote what it does not take: ${out.bytestr()}') }
		assert back.at(0).kind() == .float, out.bytestr()
		assert math.f64_bits(back.at(0).as_f64()) == math.f64_bits(f), out.bytestr()
		text := out[1..out.len - 1].bytestr()
		assert math.f64_bits(C.strtod(&char(text.str), unsafe { nil })) == math.f64_bits(f), text
	}
}

// Doubles at the edges, written by Grisu2 and read back by the parser and by strtod.
fn test_doc_float_edges() {
	mut d := jsondoc.Doc{}
	for s in ['0.30000000000000004', '5e-324', '2.2250738585072014e-308', '1.7976931348623157e308',
		'1e21', '1e22', '123456789012345680000.0', '9007199254740993.5', '0.1', '-2.5E-3', '1.255E+2',
		'-1.5e-7', '4.35e-7', '0.000001', '1e-7', '1234567.8901234567'] {
		doc := d.parse('[${s}]'.bytes()) or { panic('not taken: ${s}') }
		f := doc.at(0).as_f64()
		$if linux {
			assert math.f64_bits(f) == math.f64_bits(C.strtod(&char(s.str), unsafe { nil })), s
		}
		mut out := []u8{}
		write_float_doc(mut out, f)
		back := d.parse(out) or { panic('wrote what it does not take: ${out.bytestr()}') }
		assert back.kind() == .float, out.bytestr()
		assert math.f64_bits(back.as_f64()) == math.f64_bits(f), '${s} -> ${out.bytestr()}'
	}
}

// A float of up to 19 significant digits below 10^308 is kept as the decimal it was read
// as and written back with those digits; others, and floats made in code, as doubles.
fn test_doc_keeps_parsed_floats_as_decimals() {
	mut d := jsondoc.Doc{}
	root := d.parse('[1.50,-0.0,-2.7,1.5e300,4.35e-7,1e308,12345678901234567890.5]'.bytes())?
	m, e, neg, ok := root.at(0).as_decimal()
	assert ok && m == 150 && e == -2 && !neg
	_, _, neg1, ok1 := root.at(1).as_decimal()
	assert ok1 && neg1
	assert math.signbit(root.at(1).as_f64())
	assert root.at(2).as_int() == -2
	assert root.at(3).as_f64() == 1.5e300
	assert root.at(4).as_f64() == 4.35e-7
	_, _, _, ok5 := root.at(5).as_decimal() // 10^308: past where decimals are kept
	assert !ok5 && root.at(5).as_f64() == 1e308
	_, _, _, ok6 := root.at(6).as_decimal() // 21 significant digits
	assert !ok6 && root.at(6).kind() == .float
	_, _, _, ok7 := d.new_float(1.5).as_decimal()
	assert !ok7
	mut out := []u8{}
	encode_into(mut out, root)
	assert out.bytestr().starts_with('[1.50,-0.0,-2.7,1.5e300,4.35e-7,1e308,'), out.bytestr()
	back := d.parse(out)?
	assert back.at(6).as_f64() == 12345678901234567890.5
	// 19 digits and a power of ten come back with zeros past the 19th digit, which still
	// read as the same decimal: written again, the text is the same
	mut t := RoundTrip{}
	assert t.round_trip('[1234567901234567890e1]')? == '[12345679012345678900.0]'
	assert t.round_trip('[12345679012345678900.0]')? == '[12345679012345678900.0]'
}

fn test_doc_parses_again_without_growing() {
	mut d := jsondoc.Doc{}
	src := r'{"a":[1,2.5,"x\n",{"b":null}],"c":true}'.bytes()
	mut out := []u8{cap: 256}
	for _ in 0 .. 3 {
		root := d.parse(src) or { panic('not taken') }
		out.clear()
		encode_into(mut out, root)
	}
	before := gc_heap_usage().bytes_since_gc
	for _ in 0 .. 1000 {
		root := d.parse(src) or { panic('not taken') }
		out.clear()
		encode_into(mut out, root)
	}
	assert gc_heap_usage().bytes_since_gc == before
}

// Decoding an object into a map is bounded at max_decoded_map_keys members, so one object
// cannot cost the map an unbounded amount of work. These check the bound with plain keys.

fn object_of(keys []string) string {
	mut parts := []string{cap: keys.len}
	for key in keys {
		parts << '"${key}":1'
	}
	return '{' + parts.join(',') + '}'
}

fn decode_object_to_map(src string) !map[string]int {
	mut d := jsondoc.Doc{}
	v := d.parse(src.bytes()) or { return error('not JSON') }
	mut m := map[string]int{}
	v.decode(mut m)!
	return m
}

// An object past the limit is refused.
fn test_too_many_keys_are_refused() {
	keys := []string{len: jsondoc.max_decoded_map_keys + 1, init: 'user-${index}'}
	if _ := decode_object_to_map(object_of(keys)) {
		assert false, 'decoded an over-limit object'
	}
}

// An object at the limit still decodes.
fn test_keys_at_the_limit_decode() {
	keys := []string{len: jsondoc.max_decoded_map_keys, init: 'user-${index}'}
	m := decode_object_to_map(object_of(keys))!
	assert m.len == jsondoc.max_decoded_map_keys
	assert m['user-0'] == 1
	assert m['user-${jsondoc.max_decoded_map_keys - 1}'] == 1
}

struct Rating {
	score int
	count int
}

struct Item {
	id       int
	name     string
	category string
	price    int
	quantity int
	active   bool
	tags     []string
	rating   Rating
	total    i64
}

struct Page {
	items []Item
	count int
}

fn encoded_bytes[T](v T) []u8 {
	mut out := []u8{}
	encode_into(mut out, v)
	// Exercise the fast path with enough capacity for the entire encoding.
	mut roomy := []u8{cap: out.len}
	encode_into(mut roomy, v)
	assert roomy == out
	return out
}

fn check_encoding[T](v T, expected string) {
	out := encoded_bytes(v)
	// The comparison finishes before the output buffer goes out of scope.
	actual := unsafe { reuse_data_as_string(out) }
	assert actual == expected
}

fn sample() Page {
	a := Item{
		id:       1
		name:     'Alpha Widget'
		category: 'electronics'
		price:    328
		quantity: 15
		active:   true
		tags:     ['sale', 'new']
		rating:   Rating{
			score: 48
			count: 53
		}
		total:    4920
	}
	b := Item{
		id:       2
		name:     'Pro Valve'
		category: 'tools'
		price:    347
		quantity: 95
		rating:   Rating{
			score: 15
			count: 259
		}
		total:    32965
	}
	return Page{
		items: [a, b]
		count: 2
	}
}

fn test_matches_vlib_json_for_plain_data() {
	p := sample()
	check_encoding(p, json2.encode(p, escape_unicode: true))
	check_encoding([1, 2, 3], '[1,2,3]')
	check_encoding([]int{}, '[]')
	check_encoding(true, 'true')
	check_encoding(u64(18446744073709551615), '18446744073709551615')
	check_encoding(i64(-9223372036854775807 - 1), '-9223372036854775808')
}

struct Event {
	name string
	at   time.Time
}

// time.Time holds a &Location on V master, which a field walk cannot encode (issue #107).
fn test_time_matches_vlib_json() {
	t := time.unix(1793323412)
	check_encoding(t, '"2026-10-30T01:23:32.000Z"')
	ev := Event{
		name: 'deploy'
		at:   t
	}
	check_encoding(ev, json2.encode(ev))
	check_encoding([t], json2.encode([t]))
	now := time.now()
	check_encoding(now, json2.encode(now))
}

enum Level {
	low
	high
}

struct Mixed {
	tags  map[string]int
	ids   map[int]string
	level Level
	note  ?string
	gone  ?int
	next  &Rating = unsafe { nil }
}

// Maps, enums, options and pointers were a compile error before.
fn test_maps_enums_options_pointers_match_vlib_json() {
	m := Mixed{
		tags:  {
			'a"b': 1
			'c':   2
		}
		ids:   {
			7: 'x'
		}
		level: .high
		note:  'hi'
		next:  &Rating{
			score: 3
			count: 4
		}
	}
	check_encoding(m, json2.encode(m))
	check_encoding({
		'msg': 'ok'
	}, '{"msg":"ok"}')
	check_encoding(Level.low, '"low"')
	keys := {
		u64(18446744073709551615): 1
	}
	check_encoding(keys, json2.encode(keys))
	neg := {
		-3: true
	}
	check_encoding(neg, json2.encode(neg))
	runes := {
		`é`: 1
	}
	check_encoding(runes, json2.encode(runes))
	check_encoding(Mixed{}, json2.encode(Mixed{}))
}

enum Tone {
	soft  @[json: 'SOFT']
	loud
}

type Shape = Rating | Tone | int | string | []int

interface Area {
	area() int
}

struct Square {
	side int
}

fn (s Square) area() int {
	return s.side * s.side
}

struct Base {
	id   int
	kind string @[json: 'type']
}

struct Tagged {
	Base
	name   string @[json: 'full_name']
	secret string @[skip]
	hidden string @[json: '-']
	blank  string @[omitempty]
	zero   int    @[omitempty]
	list   []int  @[omitempty]
	opt    ?int   @[json: "o"]
	must   ?int   @[json_null]
	tone   Tone
	shapes []Shape
	shape  Shape = 0
	area   Area  = Square{2}
}

// Field attributes, embedded structs, sum types and interfaces, as x.json2 writes them.
fn test_attrs_embeds_sumtypes_match_vlib_json() {
	t := Tagged{
		id:     7
		kind:   'k'
		name:   'n'
		secret: 's'
		hidden: 'h'
		opt:    3
		shapes: [Shape(Rating{
			score: 1
			count: 2
		}), Tone.soft, 5, 'x', [1, 2]]
		shape:  Rating{}
	}
	check_encoding(t, json2.encode(t))
	check_encoding(Tagged{}, json2.encode(Tagged{}))
	check_encoding(Tone.soft, '"SOFT"')
	check_encoding(Shape(4), '4')
}

struct WithRaw {
	id   int
	tags string @[raw]
	note string @[json: 'n'; raw]
}

// A @[raw] string field holds JSON text, as vlib json decodes into one: written as it
// is, null when empty.
fn test_raw_fields_are_written_as_they_are() {
	check_encoding(WithRaw{
		id:   1
		tags: '["a", "b"]'
		note: '{"x":1}'
	}, '{"id":1,"tags":["a", "b"],"n":{"x":1}}')
	check_encoding(WithRaw{}, '{"id":0,"tags":null,"n":null}')
}

fn test_strings_are_escaped() {
	check_encoding('plain', '"plain"')
	check_encoding('q"b\\s/', '"q\\"b\\\\s/"')
	check_encoding('a\nb\rc\td\x08e\x0cf', '"a\\nb\\rc\\td\\be\\ff"')
	check_encoding('\x01\x1f', '"\\u0001\\u001f"')
	check_encoding('café', '"café"')
}

// write_string checks eight bytes a turn, then the tail one by one: an escape must be
// found at every offset, and bytes at or just past the edges of the tests must pass.
fn test_escapes_are_found_at_every_offset() {
	escapes := {
		u8(`"`):  '\\"'
		u8(`\\`): '\\\\'
		u8(`\n`): '\\n'
		u8(0x01): '\\u0001'
		u8(0x1f): '\\u001f'
	}
	mut b := []u8{len: 20, init: `a`}
	padding := []u8{len: b.len - 1, init: `a`}
	mut expected := []u8{cap: 32}
	for c, want in escapes {
		for at in 0 .. b.len {
			b[at] = c
			expected.clear()
			expected << `"`
			expected << padding[..at]
			expected << json_input(want)
			expected << padding[at..]
			expected << `"`
			check_encoding(json_output(b), json_output(expected))
			b[at] = `a`
		}
	}
	clean := ' !#[]~\x7f' + 'é'.repeat(4) + '0123456789'
	check_encoding(clean, '"' + clean + '"')
}

// Short strings and the tail of long ones take other paths than the eight-byte turns:
// every length, with an escape at every offset and with none.
fn test_escapes_are_found_in_strings_of_every_length() {
	for n in 0 .. 70 {
		plain := 'b'.repeat(n)
		check_encoding(plain, '"' + plain + '"')
		for at in 0 .. n {
			for c, want in {
				u8(`"`):  '\\"'
				u8(0x1f): '\\u001f'
			} {
				mut b := []u8{len: n, init: `b`}
				b[at] = c
				check_encoding(b.bytestr(), '"' + 'b'.repeat(at) + want + 'b'.repeat(n - 1 - at) +
					'"')
			}
			// and a second escape after it: the scan resumes past the first
			for at2 in at + 1 .. n {
				mut b := []u8{len: n, init: `b`}
				b[at] = `"`
				b[at2] = `\n`
				check_encoding(b.bytestr(), '"' + 'b'.repeat(at) + '\\"' + 'b'.repeat(at2 - at - 1) +
					'\\n' + 'b'.repeat(n - 1 - at2) + '"')
			}
		}
	}
}

fn test_integers_at_every_digit_count() {
	mut p := u64(1)
	for _ in 0 .. 20 {
		for v in [p - 1, p, p + 1]! {
			check_encoding(v, v.str())
		}
		p *= 10
	}
	check_encoding(u64(0), '0')
	check_encoding(i64(-9223372036854775807) - 1, '-9223372036854775808')
}

fn round_trip_float(f f64) f64 {
	out := encoded_bytes(f)
	return json_output(out).f64()
}

fn test_floats_round_trip() {
	for f in [0.0, 1.5, -2.25, 0.1, 1e300, 123456.789]! {
		assert round_trip_float(f) == f, f.str()
	}
	check_encoding(0.1, '0.1')
	check_encoding(29.99, '29.99')
	check_encoding(f32(0.1), '0.1')
	third := 1.0 / 3.0
	assert round_trip_float(third) == third
	assert round_trip_float(1e300) == 1e300
	check_encoding(math.nan(), 'null')
	check_encoding(math.inf(1), 'null')
}

// A slice has the array's bytes after it: what is written goes into a copy.
fn test_encoding_into_a_slice_leaves_its_array_alone() {
	whole := 'keep me as I am'.bytes()
	mut out := unsafe { whole[..4] }
	assert encode_into(mut out, 'x') == 3
	assert out.bytestr() == 'keep"x"'
	assert whole.bytestr() == 'keep me as I am'
}

// Every length of what is already there, so that each writer meets the end of the buffer.
fn test_a_buffer_grows_at_any_point() {
	p := sample()
	want := encoded_bytes(p).bytestr()
	for cap in 0 .. want.len + 40 {
		mut out := []u8{cap: cap}
		out << `>`
		assert encode_into(mut out, p) == want.len
		assert out.bytestr() == '>' + want
	}
}

fn test_encoding_allocates_nothing() {
	p := sample()
	mut out := []u8{cap: 4096}
	encode_into(mut out, p)
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 10000 {
		unsafe {
			out.len = 0
		}
		encode_into(mut out, p)
		encode_into(mut out, 3.25)
	}
	assert u64(gc_heap_usage().total_bytes) - before == 0
}

@[flag]
enum Perm {
	read
	write
}

struct PermHolder {
	perm Perm
}

// An enum value with no single member (several flag bits, or a cast number)
// must still produce valid JSON: its integer value, not an empty field.
fn test_flag_enum_without_a_member_encodes_as_number() {
	check_encoding(PermHolder{ perm: .read | .write }, '{"perm":3}')
	check_encoding(PermHolder{ perm: unsafe { Perm(0) } }, '{"perm":0}')
	check_encoding(PermHolder{ perm: .read }, '{"perm":"read"}')
	check_encoding(PermHolder{ perm: .write }, '{"perm":"write"}')
	unknown := 7
	check_encoding(unsafe { Perm(unknown) }, '7')
}

@[flag]
enum Wide as u64 {
	a0
	a1
	a2
	a3
	a4
	a5
	a6
	a7
	a8
	a9
	a10
	a11
	a12
	a13
	a14
	a15
	a16
	a17
	a18
	a19
	a20
	a21
	a22
	a23
	a24
	a25
	a26
	a27
	a28
	a29
	a30
	a31
	a32
	a33
	a34
	a35
	a36
	a37
	a38
	a39
	a40
	a41
	a42
	a43
	a44
	a45
	a46
	a47
	a48
	a49
	a50
	a51
	a52
	a53
	a54
	a55
	a56
	a57
	a58
	a59
	a60
	a61
	a62
	a63
}

enum SmallUnsigned as u8 {
	zero
}

enum MidUnsigned as u32 {
	zero
}

enum SmallSigned as i8 {
	zero
}

enum PlainSigned {
	zero
}

enum BigSigned as i64 {
	zero
}

enum BigUnsigned as u64 {
	zero
}

// The number has the sign and the width of the enum's backing type.
fn test_enum_without_a_member_encodes_its_backing_value() {
	wide := Wide.a0 | .a63
	check_encoding(wide, '9223372036854775809')
	check_encoding(wide, json2.encode(wide, enum_as_int: true))
	check_encoding(Wide.a63, '"a63"')
	small := u8(200)
	check_encoding(unsafe { SmallUnsigned(small) }, '200')
	mid := u32(4294967295)
	check_encoding(unsafe { MidUnsigned(mid) }, '4294967295')
	negative := -5
	check_encoding(unsafe { SmallSigned(negative) }, '-5')
	check_encoding(unsafe { PlainSigned(negative) }, '-5')
	big := i64(-5000000000)
	check_encoding(unsafe { BigSigned(big) }, '-5000000000')
	check_encoding(unsafe { BigSigned(-big) }, '5000000000')
	max := u64(18446744073709551615)
	check_encoding(unsafe { BigUnsigned(max) }, '18446744073709551615')
}

fn test_enum_numbers_allocate_nothing() {
	wide := Wide.a0 | .a63
	negative := -5
	plain := unsafe { PlainSigned(negative) }
	mut out := []u8{cap: 4096}
	encode_into(mut out, wide)
	encode_into(mut out, plain)
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 10000 {
		unsafe {
			out.len = 0
		}
		encode_into(mut out, wide)
		encode_into(mut out, plain)
	}
	assert u64(gc_heap_usage().total_bytes) - before == 0
}

fn test_attributes_allocate_nothing() {
	w := WithRaw{
		id:   1
		tags: '[]'
	}
	mut out := []u8{cap: 4096}
	encode_into(mut out, w)
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 10000 {
		unsafe {
			out.len = 0
		}
		encode_into(mut out, w)
	}
	assert u64(gc_heap_usage().total_bytes) - before == 0
}
