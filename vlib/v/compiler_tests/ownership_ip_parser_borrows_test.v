import os

fn test_ownership_ip_parsers_preserve_source() {
	root := os.join_path(os.vtmp_dir(), 'ownership_ip_parser_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import net

fn main() {
	ip := "127.0.0.1".to_owned()
	assert net.parse_ip(ip)! == u32(0x7f000001)
	assert ip == "127.0.0.1"
	cidr := "192.168.1.77/24".to_owned()
	block := net.parse_cidr(cidr)!
	assert block.prefix == 24
	assert block.network() == "192.168.1.0"
	assert cidr == "192.168.1.77/24"
	bad := "256.0.0.1".to_owned()
	net.parse_ip(bad) or { assert err.msg().contains("bad IPv4 address") }
	assert bad == "256.0.0.1"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
