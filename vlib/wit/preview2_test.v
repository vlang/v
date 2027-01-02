module wit

import os

const fixtures = os.join_path(@DIR, 'testdata', 'wasi')
const tmp_dir = os.join_path(os.vtmp_dir(), 'wit_preview2_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(tmp_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(tmp_dir) or {}
}

fn check_generated(name string, gen string) {
	path := os.join_path(tmp_dir, '${name}.v')
	os.write_file(path, gen) or { panic(err) }
	res := os.exec([@VEXE, '-check', path])
	assert res.exit_code == 0, res.output
}

fn preview2_case(name string, wit_file string, must_contain []string) {
	src := os.read_file(os.join_path(fixtures, wit_file)) or { panic(err) }
	doc := parse(src) or { panic(err) }
	assert doc.interfaces.len > 0, 'expected interfaces in ${wit_file}'
	gen := doc.to_v() or { panic(err) }
	check_generated(name, gen)
	for s in must_contain {
		assert gen.contains(s), 'generated ${name} bindings must contain ${s}'
	}
}

fn test_preview2_io() {
	preview2_case('io', 'io_streams.wit', [
		'pub struct Input_stream',
		'(mut self Input_stream) read',
	])
}

fn test_preview2_clocks() {
	preview2_case('clocks', 'clocks_wall.wit', [
		'pub struct Datetime',
		'pub fn now',
	])
}

fn test_preview2_random() {
	preview2_case('random', 'random.wit', [
		'pub fn get_random_bytes',
	])
}

fn test_preview2_cli() {
	src := os.read_file(os.join_path(fixtures, 'cli_command.wit')) or { panic(err) }
	doc := parse(src) or { panic(err) }
	assert doc.worlds.len == 1
	assert doc.worlds[0].name == 'command'
	check_generated('cli', doc.to_v() or { panic(err) })
}

fn test_preview2_filesystem() {
	preview2_case('filesystem', 'fs_types.wit', [
		'pub struct Descriptor',
		'(mut self Descriptor) read_via_stream',
	])
}

fn test_preview2_sockets() {
	preview2_case('sockets-network', 'sock_network.wit', [
		'pub struct Network',
		'pub type Ipv4_address',
	])
	preview2_case('sockets-instance-network', 'sock_instance-network.wit', [
		'pub fn instance_network',
	])
	preview2_case('sockets-ip-name-lookup', 'sock_ip-name-lookup.wit', [
		'pub fn resolve_addresses',
	])
	preview2_case('sockets-tcp', 'sock_tcp.wit', [
		'pub struct Tcp_socket',
		'(mut self Tcp_socket) start_bind',
	])
	preview2_case('sockets-tcp-create', 'sock_tcp-create-socket.wit', [
		'pub fn create_tcp_socket',
	])
	preview2_case('sockets-udp', 'sock_udp.wit', [
		'pub struct Udp_socket',
	])
	preview2_case('sockets-udp-create', 'sock_udp-create-socket.wit', [
		'pub fn create_udp_socket',
	])
}

// Every fixture is one file of a package, so most of them need `partial`.
fn test_all_fixtures_validate_and_roundtrip() {
	files := os.ls(fixtures) or { panic(err) }
	assert files.len == 14
	for file in files {
		src := os.read_file(os.join_path(fixtures, file)) or { panic(err) }
		doc := parse(src) or { panic('${file}: ${err}') }
		validate(doc, partial: true) or { panic('${file}: ${err}') }
		printed := doc.str()
		reparsed := parse(printed) or { panic('${file}: ${err}\n${printed}') }
		assert reparsed == doc, file
	}
}

// A package with all its files has no unknown interfaces. Only other packages are external.
fn test_complete_package_validates() {
	mut src := 'package wasi:sockets@0.2.8;\n'
	for file in os.ls(fixtures) or { panic(err) } {
		if file.starts_with('sock_') {
			src += os.read_file(os.join_path(fixtures, file)) or { panic(err) }
		}
	}
	doc := parse(src) or { panic(err) }
	assert doc.interfaces.len == 7
	validate(doc) or { panic(err) }
	gen := doc.to_v() or { panic(err) }
	assert gen.contains('pub fn create_tcp_socket(address_family Ip_address_family) !Tcp_socket')
	assert gen.contains('(mut self Tcp_socket) start_bind(network &Network, local_address Ip_socket_address) !'), gen
	check_generated('sockets', gen)
}
