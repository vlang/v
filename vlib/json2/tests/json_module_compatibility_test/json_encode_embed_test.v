// vtest vflags: -w
import json2

struct Json2 {
	inner []f64
}

struct Json {
	Json2
	test f64
}

struct Article {
	title       string
	description string
}

struct ArticlePlus {
	Article
	perex string
}

fn test_round_trip_embedded_fields() {
	str := '{"inner":[1,2,3,4,5],"test":1.2}'
	data := json2.decode[Json](str)!
	assert data.inner.len == 5
	assert data.inner[0] == 1.0
	assert data.inner[4] == 5.0
	assert data.test == 1.2

	data_json := json2.encode(data, escape_unicode: true)
	assert data_json == str
}

fn test_encode_array_of_embedded_structs() {
	list_of_object := [
		ArticlePlus{
			title:       'One good title'
			description: 'this is the first'
		},
		ArticlePlus{
			title:       'Other good title'
			description: 'more one'
		},
		ArticlePlus{
			title:       'Other good title'
			description: 'more one'
			perex:       'good perex'
		},
	]
	assert json2.encode(list_of_object, escape_unicode: true) == '[{"title":"One good title","description":"this is the first","perex":""},{"title":"Other good title","description":"more one","perex":""},{"title":"Other good title","description":"more one","perex":"good perex"}]'
}

fn test_decode_embedded_fields() {
	str := '{
		"inner": [1, 2, 3, 4, 5],
		"test": 1.0
	}'
	data := json2.decode[Json](str)!
	assert data.inner.len == 5
	assert data.inner[0] == 1.0
	assert data.inner[4] == 5.0
	assert data.test == 1.0
}
