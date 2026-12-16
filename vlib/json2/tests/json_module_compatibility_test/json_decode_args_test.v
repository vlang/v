import json2 as json
import os

struct DbConfig {}

fn test_json_decode_with_option_arg() {
	if ret := print_info() {
		println(ret)
	} else {
		println(err)
	}
	assert true
}

fn print_info() !string {
	dbconf := json.decode[DbConfig](os.read_file('dbconf.json')!)!
	println(dbconf)
	return '${dbconf}'
}

struct TodoDto {
	foo int
}

fn test_decode_with_encode_arg() {
	body := TodoDto{}
	ret := json.decode[TodoDto](json.encode(body))!
	println(ret)
	assert ret.foo == 0
}
