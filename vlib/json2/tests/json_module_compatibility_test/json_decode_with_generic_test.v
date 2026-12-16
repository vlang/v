// vtest vflags: -w
import json2

struct Result[T] {
	ok     bool
	result T
}

struct User {
	id       int
	username string
}

struct Box[T] {
	items []T
}

fn func[T]() !T {
	text := '{"ok": true, "result":{"id":37467243, "username": "ciao"}}'
	a := json2.decode[Result[T]](text)!
	return a.result
}

fn string_decode[T](text string) !T {
	return json2.decode[T](text)
}

fn open_box[T](text string) ![]T {
	box := string_decode[Box[T]](text)!
	return box.items
}

fn test_decode_with_generic_struct() {
	ret := func[User]()!
	println(ret)
	assert ret.id == 37467243
	assert ret.username == 'ciao'
}

fn test_decode_with_nested_generic_struct() {
	text := '{"items":[{},{"id":37467243,"username":"ciao"},{}]}'
	items := open_box[User](text)!
	assert items.len == 3
	assert items[0].id == 0
	assert items[0].username == ''
	assert items[1].id == 37467243
	assert items[1].username == 'ciao'
	assert items[2].id == 0
	assert items[2].username == ''
}

struct Response[T] {
	time string
	cars []T
}

struct Car {
	brand string
	power int
}

fn string_to_response[T](text string) {
	result := json2.decode[[]Response[T]](text) or { panic(err) }
	println(result)
	assert result.len == 2
	assert result[0].time == '12ms'
	assert result[0].cars[0].brand == 'Ferrari'
	assert result[0].cars[0].power == 232
	assert result[0].cars[1].brand == 'Lamborghini'
	assert result[0].cars[1].power == 345
	assert result[1].time == '12ms'
	assert result[1].cars[0].brand == 'Ferrari'
	assert result[1].cars[0].power == 232
	assert result[1].cars[1].brand == 'Lamborghini'
	assert result[1].cars[1].power == 345
}

fn test_json_decode_with_generic_array() {
	text := '[
{ "time":"12ms",
  "cars":[
	{"brand":"Ferrari","power":232},
	{"brand":"Lamborghini", "power":345}
  ]},
{ "time":"12ms",
  "cars":[
	{"brand":"Ferrari","power":232},
	{"brand":"Lamborghini", "power":345}
  ]}
]'

	string_to_response[Car](text)
}
