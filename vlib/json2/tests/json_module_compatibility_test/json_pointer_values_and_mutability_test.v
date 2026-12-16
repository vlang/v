// vtest vflags: -w
import json2

struct Message {
mut:
	id       int
	text     string
	reply_to &Message
}

struct OptionalMessage {
mut:
	id       int
	text     string
	reply_to ?&OptionalMessage
}

fn test_json_decode_struct_ptr() {
	mut json_data := '{"id": 1, "text": "Hello", "reply_to": {"id": 2, "text": "Hi"}}'
	mut message := json2.decode[Message](json_data)!
	assert message.reply_to.id == 2

	json_data = '{"id": 1, "text": "Hello", "reply_to": {"id": 2, "text": "Hi", "reply_to": {}}}'
	message = json2.decode[Message](json_data)!
	assert message.reply_to.reply_to.reply_to == unsafe { nil }

	json_data = '{"id": 1, "text": "Hello", "reply_to": {"id": 2, "text": "Hi", "reply_to": {"id": 5}}}'
	message = json2.decode[Message](json_data)!
	assert message.reply_to.reply_to.id == 5
}

fn test_recursive_optional_struct_ptr() {
	json_data := '{"id": 1, "text": "Hello", "reply_to": {"id": 2, "text": "Hi", "reply_to": null}}'
	message := json2.decode[OptionalMessage](json_data)!
	reply := message.reply_to or {
		assert false
		return
	}

	assert reply.id == 2
	assert reply.text == 'Hi'
	assert reply.reply_to == none
}

struct RefArrayItem {
	a int
}

fn ref_array_item(value int, is_nil bool) &RefArrayItem {
	return if is_nil {
		unsafe { nil }
	} else {
		&RefArrayItem{
			a: value
		}
	}
}

fn test_json_encode_array_of_references_with_nil() {
	value := [
		ref_array_item(1, false),
		ref_array_item(0, true),
		ref_array_item(2, false),
	]
	assert json2.encode(value, escape_unicode: true) == '[{"a":1},null,{"a":2}]'
}

struct Number {
	min int
	max int
}

pub struct Resp {
pub:
	options []string                 @[omitempty]
	number  &Number = unsafe { nil } @[omitempty]
}

fn (r Resp) str() string {
	return json2.encode(r, escape_unicode: true)
}

fn test_json_encode_ptr() {
	r1 := Resp{
		options: ['first', 'second']
	}
	r2 := Resp{
		number: &Number{0, 0}
	}
	r3 := Resp{
		number: &Number{1, 2}
	}
	assert r1.str() == '{"options":["first","second"]}'
	assert r2.str() == '{"number":{"min":0,"max":0}}'
	assert r3.str() == '{"number":{"min":1,"max":2}}'
}

struct PostTag {
	id         string
	parent     ?&PostTag
	visibility string
	created_at string @[json: 'createdAt']
	metadata   string @[raw]
}

fn test_json_encode_recursive_ptr() {
	new_post_tag := &PostTag{}
	assert json2.encode(new_post_tag, escape_unicode: true) == '{"id":"","visibility":"","createdAt":"","metadata":""}'

	new_post_tag2 := PostTag{
		parent: new_post_tag
	}
	assert json2.encode(new_post_tag2, escape_unicode: true) == '{"id":"","parent":{"id":"","visibility":"","createdAt":"","metadata":""},"visibility":"","createdAt":"","metadata":""}'
}

struct User {
	name string
}

struct MyStruct {
	user   &User //
	users  map[string]User
	users2 map[string]&User
}

fn test_json_encode_with_ptr() {
	user := User{
		name: 'foo'
	}
	data := MyStruct{
		user:   &user
		users:  {
			'keyfoo': user
		}
		users2: {
			'keyfoo': &user
		}
	}

	assert json2.encode(data, escape_unicode: true) == '{"user":{"name":"foo"},"users":{"keyfoo":{"name":"foo"}},"users2":{"keyfoo":{"name":"foo"}}}'
}

pub enum PlatformType {
	unknown
	osx
	ubuntu
	alpine
}

pub enum CPUType {
	unknown
	intel
	arm
	intel32
	arm32
}

@[heap]
pub struct Node {
pub:
	name string = 'mymachine'
pub mut:
	platform    PlatformType
	cputype     CPUType
	done        map[string]string
	environment map[string]string
}

pub fn (mut node Node) save() ! {
	data := json2.encode(node, escape_unicode: true)
	dump(data)
}

fn test_encode_with_mut_struct() {
	mut n := Node{
		platform: .osx
		cputype:  .unknown
	}
	n.save() or { panic(err) }
}

fn q_and_a(mut db_json map[string][]string) {
	x := json2.encode(db_json, escape_unicode: true)
	assert x == '{}'
}

fn test_main() {
	mut db_json := json2.decode[map[string][]string{}]('{}')!
	assert db_json == {}
	q_and_a(mut db_json)
}
