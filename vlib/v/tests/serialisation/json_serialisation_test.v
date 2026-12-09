// vtest vflags: -w
import json2

struct JsonMutReceiver {
	value string
}

fn (mut receiver JsonMutReceiver) encode() string {
	return json2.encode(receiver, escape_unicode: true)
}

fn test_json_encode_mut_receiver_uses_value_type() {
	mut receiver := JsonMutReceiver{
		value: 'encoded'
	}
	assert receiver.encode() == '{"value":"encoded"}'
}

struct Abc {
	my_ints [6]int
	my_strs [2]string
	my_arr  []int
}

struct Fixed_Array {
	abc [5]Abc
}

fn test_json_serialisation_of_fixed_arrays() {
	a := Fixed_Array{[
		Abc{
			my_ints: [1, 2, 3, 4, 5, 6]!
			my_strs: ['zzzddddddddddd', 'www']!
			my_arr:  [1, 2, 3]
		},
		Abc{
			my_ints: [7, 8, 9, 10, 11, 12]!
			my_strs: ['zzz', 'www']!
			my_arr:  [1, 2, 3]
		},
		Abc{
			my_ints: [13, 14, 15, 16, 17, 18]!
			my_strs: ['zzzaaaaaaaa', 'www111111112333']!
			my_arr:  [1, 2, 3, 4, 4, 4, 4, 4, 4, 5, 5, 7, 1, 2, 3, 4, 5]
		},
		Abc{
			my_ints: [19, 21, 23, 10, 50444, 3331]!
			my_strs: ['zzz', 'www']!
			my_arr:  [1, 2, 3]
		},
		Abc{
			my_ints: [20, 22, 24, 44, 560, 640]!
			my_strs: ['zzz', 'www']!
			my_arr:  [1, 2, 3]
		},
	]!}
	s := json2.encode(a, escape_unicode: true)
	dump(s)
	b := json2.decode[Fixed_Array](s)!
	dump(b)
	assert a == b
}

struct Window {
pub mut:
	width  f64
	height f64
}

fn make_default_window_settings() Window {
	return Window{
		width:  1280
		height: 720
	}
}

struct Settings {
pub mut:
	window Window = make_default_window_settings()
}

fn test_encoding_works() {
	mut settings := Settings{}
	dump(settings)
	encoded := json2.encode(settings, escape_unicode: true)
	println(encoded)
	assert encoded == '{"window":{"width":1280,"height":720}}'
}

type Issue26826Value = Issue26826Nil | string

struct Issue26826Nil {}

struct Issue26826Session {
	id string
}

fn issue_26826_load(v Issue26826Value) !Issue26826Session {
	match v {
		string {
			loaded_session := json2.decode[Issue26826Session](v)!
			return loaded_session
		}
		else {
			return error('bad')
		}
	}
}

fn test_match_sumtype_smartcast_json_decode_call() {
	session := issue_26826_load('{"id":"a"}') or {
		assert false, err.msg()
		return
	}
	assert session.id == 'a'
}

@[heap]
struct Foo {
	a &int
	b &string
	c &f64
	d &&int
	e &&&string
}

struct FooOption {
mut:
	a ?&int
	b ?&string
	c ?&f64
	d ?&&int
	e ?&&&string
}

fn test_ptr() {
	data := '{ "a": 123, "b": "foo", "c": 1.2, "d": 321, "e": "bar"}'
	foo := json2.decode[Foo](data)!
	println(foo)

	assert dump(*foo.a) == 123
	assert dump(*foo.b) == 'foo'
	assert dump(*foo.c) == 1.2
	assert dump(**foo.d) == 321
	assert dump(***foo.e) == 'bar'

	assert dump(json2.encode(foo, escape_unicode: true)) == '{"a":123,"b":"foo","c":1.2,"d":321,"e":"bar"}'
}

fn test_option_ptr() ? {
	data := '{ "a": 123, "b": "foo", "c": 1.2, "d": 321, "e": "bar"}'
	foo := json2.decode[FooOption](data) or { return none }
	println(foo)

	assert dump(*foo.a?) == 123
	assert dump(*foo.b?) == 'foo'
	assert dump(*foo.c?) == 1.2
	assert dump(**foo.d?) == 321
	assert dump(***foo.e?) == 'bar'

	// Encoding `?&&int` checks a comptime condition on the substituted type, which used
	// to be split at its `&&` like a logical AND.
	assert dump(json2.encode(foo, escape_unicode: true)) == '{"a":123,"b":"foo","c":1.2,"d":321,"e":"bar"}'
}
