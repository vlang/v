// vtest vflags: -w
import json2

type Prices = Price | []Price

pub struct ShopResponseData {
	attributes Attributes
}

struct Attributes {
	price ?Prices
}

struct Price {
	net f64
}

type Animal = Cat | Dog

struct Cat {
	cat_name string
}

struct Dog {
	dog_name string
}

fn test_main() {
	data := '{"attributes": {"price": [{"net": 1, "_type": "Price"}, {"net": 2, "_type": "Price"}]}}'
	entity := json2.decode[ShopResponseData](data) or { panic(err) }
	assert entity == ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1
			}, Price{
				net: 2
			}])
		}
	}

	data2 := '{"attributes": {"price": {"net": 1, "_type": "Price"}}}'
	entity2 := json2.decode[ShopResponseData](data2) or { panic(err) }
	assert entity2 == ShopResponseData{
		attributes: Attributes{
			price: Prices(Price{
				net: 1
			})
		}
	}

	data3 := json2.encode(ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1.2
			}])
		}
	},
		escape_unicode: true
	)
	assert data3 == '{"attributes":{"price":[{"net":1.2,"_type":"Price"}]}}'

	entity3 := json2.decode[ShopResponseData](data3) or { panic(err) }
	assert entity3 == ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1.2
			}])
		}
	}
}

fn test_sum_types() {
	data1 := json2.encode(Animal(Dog{
		dog_name: 'Caramelo'
	}),
		escape_unicode: true
	)
	assert data1 == '{"dog_name":"Caramelo","_type":"Dog"}'

	s := '{"_type":"Cat","cat_name":"Whiskers"}'
	animal := json2.decode[Animal](s) or {
		println(err)
		assert false
		return
	}

	assert animal is Cat
	if animal is Cat {
		assert animal.cat_name == 'Whiskers'
	} else {
		assert false, 'Wrong sumtype decode. In this case animal is a Cat'
	}

	s2 := '[{"_type":"Cat","cat_name":"Whiskers"}, {"_type":"Dog","dog_name":"Goofie"}]'

	animals := json2.decode[[]Animal](s2) or {
		println(err)
		assert false
		return
	}

	assert animals.len == 2
	assert animals[0] is Cat
	assert animals[1] is Dog
	cat := animals[0] as Cat
	dog := animals[1] as Dog
	assert cat.cat_name == 'Whiskers'
	assert dog.dog_name == 'Goofie'

	// The asserts above narrow `animals[0]` to `Cat`. As the json2 README describes, vfmt
	// leaves such an encode to the author, who casts it back to the sum type.
	j := json2.encode(Animal(animals[0]), escape_unicode: true)
	assert j == '{"cat_name":"Whiskers","_type":"Cat"}'
}

type Value = string | i32

struct Node {
	value Value
}

fn test_sum_types_with_i32() {
	data1 := json2.encode([Node{i32(128)}, Node{'mystring'}], escape_unicode: true)
	assert data1 == '[{"value":128},{"value":"mystring"}]'

	node := json2.decode[[]Node](data1) or {
		println(err)
		assert false
		return
	}
	assert node.len == 2
	assert node[0].value == Value(i32(128))
	assert node[1].value == Value('mystring')
}

struct Test {
	optional_sumtype ?MySumtype
}

type MySumtype = int | string

fn test_simple() {
	test := Test{}
	encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{}'
}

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
