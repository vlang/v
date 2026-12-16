module yaml

import os

enum Role {
	worker
	manager
}

struct Address {
	city string
	zip  int
}

struct AppConfig {
	name    string
	role    Role @[json: 'role']
	enabled bool
	ports   []int
	address Address
	notes   string
}

fn test_parse_doc_queries_and_block_scalars() ! {
	doc := parse_text('title: Example
config: { enabled: true, retries: 3 }
servers:
  - host: api.local
    ports: [80, 443]
  - host: jobs.local
quoted:
  "a.b": 7
notes: |
  first line
  second line
folded: >
  hello
  world
')!

	assert doc.value('title').string() == 'Example'
	assert doc.value('config.enabled').bool()
	assert doc.value('config.retries').int() == 3
	assert doc.value('servers[0].host').string() == 'api.local'
	assert doc.value('servers[0].ports[1]').int() == 443
	assert doc.value('quoted."a.b"').int() == 7
	assert doc.value('notes').string() == 'first line\nsecond line\n'
	assert doc.value('folded').string() == 'hello world\n'
}

fn test_generic_encode_decode_with_json_attrs() ! {
	config := AppConfig{
		name:    'worker'
		role:    .manager
		enabled: true
		ports:   [8080, 9090]
		address: Address{
			city: 'Springwood'
			zip:  1428
		}
		notes:   'line one\nline two'
	}

	encoded := encode(config)
	assert encoded.contains('"role": "manager"')
	assert encoded.contains('"address":')
	assert encoded.contains('- 8080')
	// The port must be written as an integer, not as `8080.0`.
	assert !encoded.contains('8080.0')

	decoded := decode[AppConfig](encoded)!
	assert decoded == config
}

fn test_file_helpers() ! {
	path := os.join_path(os.vtmp_dir(), 'yaml_test_${os.getpid()}.yml')
	defer {
		os.rm(path) or {}
	}
	config := AppConfig{
		name:    'batch11'
		role:    .worker
		enabled: false
		ports:   [7000]
		address: Address{
			city: 'Moscow'
			zip:  101000
		}
		notes:   'plain'
	}

	encode_file(path, config)!
	decoded := decode_file[AppConfig](path)!
	assert decoded == config

	doc := parse_file(path)!
	assert doc.value('name').string() == 'batch11'
	assert doc.value('role').string() == 'worker'
	assert doc.value('address.city').string() == 'Moscow'
}

struct Numbers {
	small    int
	port     u16
	big      u64
	smallest i64
	ratio    f64
	tenths   f32
	nested   []int
	by_name  map[string]int
}

// Integers must not be written as floats. `encode` used to route the JSON text
// through `json2.Any`, which decodes every number as an `f64`.
fn test_encode_keeps_integers_integral() ! {
	encoded := encode[Numbers](Numbers{5, 8080, 0, 0, 0.0, 0.0, [1, 2], {
		'a': 3
	}})
	doc := parse_text(encoded)!
	assert doc.value('small').type_name() != 'f64'
	assert doc.value('port').type_name() != 'f64'
	assert doc.value('nested[0]').type_name() != 'f64'
	assert doc.value('by_name.a').type_name() != 'f64'
	assert doc.value('small').int() == 5
	assert doc.value('port').int() == 8080
	assert !encoded.contains('5.0')
	assert !encoded.contains('8080.0')
}

// Values above 2^53 cannot survive a detour through `f64`.
fn test_encode_keeps_64_bit_integers_exact() ! {
	encoded := encode[Numbers](Numbers{0, 0, 18446744073709551615, -9223372036854775808, 0.0, 0.0, [], {}})
	assert encoded.contains('18446744073709551615')
	assert encoded.contains('-9223372036854775808')
	back := decode[Numbers](encoded)!
	assert back.big == u64(18446744073709551615)
	assert back.smallest == i64(-9223372036854775808)
}

// Floats are still written as floats.
fn test_encode_keeps_floats() ! {
	encoded := encode[Numbers](Numbers{0, 0, 0, 0, 1.5, 0.25, [], {}})
	doc := parse_text(encoded)!
	assert doc.value('ratio').type_name() == 'f64'
	assert doc.value('tenths').type_name() == 'f64'
	assert doc.value('ratio').f64() == 1.5
	assert doc.value('tenths').f64() == 0.25
	assert encoded.contains('1.5')
	assert encoded.contains('0.25')
}

// An empty collection used to be written on its own line, which the parser then
// rejected with "expected a mapping entry".
fn test_encode_keeps_empty_collections_readable() ! {
	encoded := encode[Numbers](Numbers{1, 2, 3, 4, 1.5, 2.5, [], {}})
	assert encoded.contains('[]')
	assert encoded.contains('{}')
	doc := parse_text(encoded)!
	assert doc.value('nested').array().len == 0
	assert doc.value('by_name').as_map().len == 0
}

fn test_to_yaml_of_empty_collections_is_reparseable() ! {
	// The plain `Any` path, which `encode` does not go through.
	doc := parse_text('a: []\nb: {}\nc: [[]]\n')!
	printed := doc.to_yaml()
	assert printed.contains('[]')
	assert printed.contains('{}')
	again := parse_text(printed)!
	assert again.value('a').array().len == 0
	assert again.value('b').as_map().len == 0
	assert again.value('c').array()[0].array().len == 0
}

fn test_encode_decode_round_trip_keeps_types() ! {
	original := Numbers{5, 8080, 18446744073709551615, -9223372036854775808, 1.5, 0.25, [
		1,
		2,
		3,
	], {
		'a': 4
	}}
	back := decode[Numbers](encode[Numbers](original))!
	assert back == original
}

fn test_encode_decode_round_trip_with_empty_collections() ! {
	original := Numbers{1, 2, 3, 4, 1.5, 2.5, [], {}}
	back := decode[Numbers](encode[Numbers](original))!
	assert back == original
}
