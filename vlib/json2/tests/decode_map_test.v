import json2

const data = '
{
  "comments": {
    "26788945": {
      "id": "26788945",
      "message": "some comment 1"
    },
    "26788946": {
      "id": "26788946",
      "message": "some comment 2"
    },
    "26788947": {
      "id": "26788947",
      "message": "some comment 3"
    }
  },
  "comments2": {
    "26788945": true,
    "26788946": false,
    "26788947": true
  },
  "comments3": {
    "26788945": 1,
    "26788946": 2,
    "26788947": 3
  }
}
'

pub struct Comment {
	id      string
	message string
}

struct Comments {
mut:
	comments  map[string]Comment
	comments2 map[string]bool
	comments3 map[string]int
}

fn test_decode_string_keyed_maps() {
	mut root := json2.decode[Comments](data)!
	assert root.comments.len == 3
	assert root.comments['26788945']!.id == '26788945'
	assert root.comments['26788946']!.id == '26788946'
	assert root.comments['26788947']!.id == '26788947'

	assert root.comments2['26788945']! == true
	assert root.comments2['26788946']! == false
	assert root.comments2['26788947']! == true

	assert root.comments3['26788945']! == 1
	assert root.comments3['26788946']! == 2
	assert root.comments3['26788947']! == 3
}

struct IntegerKeyFields {
	names    map[int]string
	numbers  map[int]int
	nested   map[int]map[int]string
	optional map[int]?int
}

fn test_decode_integer_map_keys() {
	names := json2.decode[map[int]string]('{"1":"a","-2":"b"}')!
	assert names.len == 2
	assert names[1] == 'a'
	assert names[-2] == 'b'
	numbers := json2.decode[map[int]int]('{"7":3}')!
	assert numbers[7] == 3
	fields := json2.decode[IntegerKeyFields]('{"names":{"1":"a"},"numbers":{"7":3},"nested":{"2":{"3":"c"}},"optional":{"4":null,"5":6}}')!
	assert fields.names[1] == 'a'
	assert fields.numbers[7] == 3
	assert fields.nested[2][3] == 'c'
	assert fields.optional.len == 2
	assert 4 in fields.optional
	assert fields.optional[4] == none
	present := fields.optional[5]
	assert present? == 6
}

fn test_decode_wide_integer_map_keys() {
	signed := json2.decode[map[i64]string]('{"-9223372036854775808":"min","9223372036854775807":"max"}')!
	assert signed[i64(-9223372036854775807) - 1] == 'min'
	assert signed[i64(9223372036854775807)] == 'max'
	unsigned := json2.decode[map[u64]string]('{"18446744073709551615":"max"}')!
	assert unsigned[u64(18446744073709551615)] == 'max'
	middle := json2.decode[map[u32]int]('{"4294967295":8}')!
	assert middle[u32(4294967295)] == 8
	small := json2.decode[map[u8]int]('{"255":7}')!
	assert small[u8(255)] == 7
}

fn test_decode_rune_map_keys() {
	runes := json2.decode[map[rune]int]('{"a":2}')!
	assert runes[rune(97)] == 2
}

struct CrossVerifyResult {
	confusion_matrix_map map[string]map[string]f64
}

fn test_main() {
	_ := json2.decode[CrossVerifyResult]('') or {
		assert err.msg().contains('1:1: Invalid json: empty string')
		return
	}
	assert false
}

fn decode_any_issue_24128(j string) !json2.Any {
	return json2.decode[json2.Any](j)
}

fn decode_map_issue_24128(j string) !map[string]json2.Any {
	return json2.decode[map[string]json2.Any](j)
}

fn test_decode_any_and_map_any_in_same_program() {
	for payload in [
		'{}',
		'{"a":"b"}',
		'{"a":1}',
		'{"a":3.14}',
		'{"a":{"b":"c"}}',
		'{"a":true}',
	] {
		decoded_any := decode_any_issue_24128(payload)!
		decoded_map := decode_map_issue_24128(payload)!

		match decoded_any {
			map[string]json2.Any {
				assert decoded_any.str() == decoded_map.str()
			}
			else {
				assert false
			}
		}
	}
}

fn test_decode_map_any_keeps_numeric_values() {
	payload := {
		'sub': json2.Any('453636')
		'aud': json2.Any('Coachonko')
		'iss': json2.Any('Coachonko')
		'nbf': json2.Any(1688229809)
		'iat': json2.Any(1688229809)
		'jti': json2.Any('e0a26a81-9cc0-4f52-b672-4f6f3d3b44a5')
		'exp': json2.Any(1688273009)
	}
	encoded := json2.encode(payload)
	decoded := json2.decode[map[string]json2.Any](encoded)!

	assert decoded.len == payload.len
	assert 'sub' in decoded
	assert 'aud' in decoded
	assert 'iss' in decoded
	assert 'nbf' in decoded
	assert 'iat' in decoded
	assert 'jti' in decoded
	assert 'exp' in decoded

	assert decoded['sub']!.str() == '453636'
	assert decoded['aud']!.str() == 'Coachonko'
	assert decoded['iss']!.str() == 'Coachonko'
	assert decoded['jti']!.str() == 'e0a26a81-9cc0-4f52-b672-4f6f3d3b44a5'
	assert decoded['nbf']!.f64() == f64(1688229809)
	assert decoded['iat']!.f64() == f64(1688229809)
	assert decoded['exp']!.f64() == f64(1688273009)
}
