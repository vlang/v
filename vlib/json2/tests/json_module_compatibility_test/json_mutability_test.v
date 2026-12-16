// vtest vflags: -w

import json2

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
