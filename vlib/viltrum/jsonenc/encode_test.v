module jsonenc

import math
import time
import x.json2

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

fn enc[T](v T) string {
	mut out := []u8{}
	encode_into(mut out, v)
	// and again with room to spare: the writers take a fast path when out has capacity
	mut roomy := []u8{cap: 4096}
	encode_into(mut roomy, v)
	assert roomy == out
	return out.bytestr()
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
	assert enc(p) == json2.encode(p, escape_unicode: true)
	assert enc([1, 2, 3]) == '[1,2,3]'
	assert enc([]int{}) == '[]'
	assert enc(true) == 'true'
	assert enc(u64(18446744073709551615)) == '18446744073709551615'
	assert enc(i64(-9223372036854775807 - 1)) == '-9223372036854775808'
}

struct Event {
	name string
	at   time.Time
}

// time.Time holds a &Location on V master, which a field walk cannot encode (issue #107).
fn test_time_matches_vlib_json() {
	t := time.unix(1793323412)
	assert enc(t) == '"2026-10-30T01:23:32.000Z"'
	ev := Event{
		name: 'deploy'
		at:   t
	}
	assert enc(ev) == json2.encode(ev)
	assert enc([t]) == json2.encode([t])
	now := time.now()
	assert enc(now) == json2.encode(now)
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
	assert enc(m) == json2.encode(m)
	assert enc({
		'msg': 'ok'
	}) == '{"msg":"ok"}'
	assert enc(Level.low) == '"low"'
	keys := {
		u64(18446744073709551615): 1
	}
	assert enc(keys) == json2.encode(keys)
	neg := {
		-3: true
	}
	assert enc(neg) == json2.encode(neg)
	runes := {
		`é`: 1
	}
	assert enc(runes) == json2.encode(runes)
	assert enc(Mixed{}) == json2.encode(Mixed{})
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
	assert enc(t) == json2.encode(t)
	assert enc(Tagged{}) == json2.encode(Tagged{})
	assert enc(Tone.soft) == '"SOFT"'
	assert enc(Shape(4)) == '4'
}

struct WithRaw {
	id   int
	tags string @[raw]
	note string @[json: 'n'; raw]
}

// A @[raw] string field holds JSON text, as vlib json decodes into one: written as it
// is, null when empty.
fn test_raw_fields_are_written_as_they_are() {
	assert enc(WithRaw{
		id:   1
		tags: '["a", "b"]'
		note: '{"x":1}'
	}) == '{"id":1,"tags":["a", "b"],"n":{"x":1}}'
	assert enc(WithRaw{}) == '{"id":0,"tags":null,"n":null}'
}

fn test_strings_are_escaped() {
	assert enc('plain') == '"plain"'
	assert enc('q"b\\s/') == '"q\\"b\\\\s/"'
	assert enc('a\nb\rc\td\x08e\x0cf') == '"a\\nb\\rc\\td\\be\\ff"'
	assert enc('\x01\x1f') == '"\\u0001\\u001f"'
	assert enc('café') == '"café"'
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
	for c, want in escapes {
		for at in 0 .. 20 {
			mut b := []u8{len: 20, init: `a`}
			b[at] = c
			assert enc(b.bytestr()) == '"' + 'a'.repeat(at) + want + 'a'.repeat(19 - at) + '"'
		}
	}
	clean := ' !#[]~\x7f' + 'é'.repeat(4) + '0123456789'
	assert enc(clean) == '"' + clean + '"'
}

fn test_integers_at_every_digit_count() {
	mut p := u64(1)
	for _ in 0 .. 19 {
		for v in [p - 1, p, p + 1] {
			assert enc(v) == v.str()
		}
		p *= 10
	}
	assert enc(u64(0)) == '0'
	assert enc(i64(-9223372036854775807) - 1) == '-9223372036854775808'
}

fn test_floats_round_trip() {
	for f in [0.0, 1.5, -2.25, 0.1, 1e300, 123456.789] {
		assert enc(f).f64() == f, f.str()
	}
	assert enc(0.1) == '0.1', enc(0.1)
	assert enc(29.99) == '29.99', enc(29.99)
	assert enc(f32(0.1)) == '0.1'
	third := 1.0 / 3.0
	assert enc(third).f64() == third
	assert enc(1e300).f64() == 1e300
	assert enc(math.nan()) == 'null'
	assert enc(math.inf(1)) == 'null'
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
