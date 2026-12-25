import os

@[range: '1..65535']
type Port = u16

@[range: '0..255']
type Byte = u8

@[range: '-128..127']
type SignedByte = i8

@[range: '-100..100']
type Tiny = i16

@[range: '1..100000']
type Id = i32

@[range: '0..2147483647']
type Big = u32

@[range: '1..100']
type Percent = u32

struct Server {
pub mut:
	port Percent
}

fn refine(raw int) !Port {
	return Port.from(raw)!
}

fn take_port(p Port) u16 {
	return u16(p)
}

fn test_range_refinement_positive_and_runtime() ! {
	assert sizeof(Port) == sizeof(u16)
	assert Port.min == 1
	assert Port.max == 65535
	literal := Port(80)
	assert u16(literal) == 80
	assert take_port(literal) == 80
	raw := u16(443)
	casted := Port(raw)
	assert u16(casted) == 443
	from_uint := Port.from(raw)!
	assert u16(from_uint) == 443
	assert u16(Port.from(80)!) == 80
	assert u16(refine(443)!) == 443
	if _ := refine(0) {
		assert false
	}
	if _ := refine(65536) {
		assert false
	}
	if _ := refine(70000) {
		assert false
	}
	assert u16(Port.from(70000) or { Port(5) }) == 5
	assert u16(Port.from(-1) or { Port(6) }) == 6
	assert u16(Port.from(u16(0)) or { Port(7) }) == 7
}

fn test_range_refinement_other_bases_and_updates() ! {
	assert sizeof(Byte) == sizeof(u8)
	assert Byte.min == 0 && Byte.max == 255
	assert u8(Byte(0)) == 0
	assert u8(Byte(255)) == 255
	assert SignedByte.min == -128 && SignedByte.max == 127
	assert i8(SignedByte(-128)) == -128
	assert i8(SignedByte(127)) == 127
	assert Tiny.min == -100 && Tiny.max == 100
	assert i16(Tiny(-100)) == -100
	assert i16(Tiny(100)) == 100
	assert i32(Id(100000)) == 100000
	assert u32(Big(2147483647)) == 2147483647
	assert u8(Byte.from(u8(42))!) == 42
	assert u8(Byte.from(256) or { Byte(1) }) == 1
	assert i8(SignedByte.from(-129) or { SignedByte(2) }) == 2
	assert u32(Big.from(u64(2147483648)) or { Big(3) }) == 3
	mut s := Server{ port: Percent(80) }
	assert u32(s.port) == 80
	s.port = Percent(90)
	assert u32(s.port) == 90
	mut arr := []Percent{}
	arr << Percent(10)
	arr[0] = Percent(20)
	assert u32(arr[0]) == 20
	mut m := map[string]Percent{}
	m['a'] = Percent(30)
	assert u32(m['a']) == 30
	raw := u32(50)
	p := Percent(raw)
	assert u32(p) == 50
	f := Percent.from(raw)!
	assert u32(f) == 50
}

fn test_range_refinement_cross_module() {
	dir := os.join_path(os.vtmp_dir(), 'range_refinement_module_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'm'))!
	defer {
		os.rmdir_all(dir) or {}
	}
	module_source := "module m\n\n@[range: '1..65535']\npub type Port = u16\n\npub fn take(p Port) u16 {\n\treturn u16(p)\n}\n"
	main_source := "import m\n\nfn parse(raw int) !m.Port {\n\treturn m.Port.from(raw)!\n}\n\nfn main() {\n\tassert m.Port.min == 1\n\tassert m.Port.max == 65535\n\tassert u16(m.Port(80)) == 80\n\tassert m.take(m.Port(443)) == 443\n\tassert u16(parse(90)!) == 90\n\tif _ := parse(70000) {\n\t\tassert false\n\t}\n\tassert u16(m.Port.from(70000) or { m.Port(5) }) == 5\n\tprintln('OK')\n}\n"
	os.write_file(os.join_path(dir, 'm', 'm.v'), module_source)!
	os.write_file(os.join_path(dir, 'main.v'), main_source)!
	res := os.exec([@VEXE, 'run', dir])
	assert res.exit_code == 0 && res.output.contains('OK'), res.output
}

fn test_range_refinement_selective_import() {
	dir := os.join_path(os.vtmp_dir(), 'range_refinement_selective_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'm'))!
	defer {
		os.rmdir_all(dir) or {}
	}
	module_source := "module m\n\n@[range: '1..65535']\npub type Port = u16\n"
	main_source := "import m { Port }\n\nfn parse(raw u16) !Port {\n\treturn Port.from(raw)!\n}\n\nfn main() {\n\tassert Port.min == 1 && Port.max == 65535\n\traw := u16(80)\n\tp := Port(raw)\n\tassert u16(p) == 80\n\tassert u16(Port.from(raw)!) == 80\n\tassert u16(Port.from(0) or { Port(5) }) == 5\n\tassert u16(parse(443)!) == 443\n\tif _ := parse(0) {\n\t\tassert false\n\t}\n\tprintln('OK')\n}\n"
	os.write_file(os.join_path(dir, 'm', 'm.v'), module_source)!
	os.write_file(os.join_path(dir, 'main.v'), main_source)!
	res := os.exec([@VEXE, 'run', dir])
	assert res.exit_code == 0 && res.output.contains('OK'), res.output
}

fn test_range_refinement_cast_is_checked_at_runtime() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_refinement_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'main.v')
	source := "@[range: '1..10']\ntype Level = u8\n\nfn to_level(raw u8) Level {\n\treturn Level(raw)\n}\n\nfn main() {\n\tassert u8(to_level(5)) == 5\n\tprintln(u8(to_level(0)))\n}\n"
	os.write_file(path, source)!
	bad := os.exec([@VEXE, 'run', path])
	assert bad.exit_code != 0 && bad.output.contains('outside integer range'), bad.output
	generic := "@[range: '1..10']\ntype Level = u8\n\nfn convert[T](raw T) Level {\n\treturn Level(raw)\n}\n\nfn main() {\n\tprintln(u8(convert(20)))\n}\n"
	os.write_file(path, generic)!
	bad_generic := os.exec([@VEXE, 'run', path])
	assert bad_generic.exit_code != 0 && bad_generic.output.contains('outside integer range'), bad_generic.output
	wide := "@[range: '0..10']\ntype Small = u8\n\n@[range: '-5..5']\ntype Signed = i8\n\nfn main() {\n\tmut raw := u64(1)\n\traw = u64(18446744073709551615)\n\tassert u8(Small.from(raw) or { Small(9) }) == 9\n\tassert u8(Small.from(1.9) or { Small(8) }) == 8\n\tassert u8(Small.from(u64(7)) or { Small(8) }) == 7\n\tprintln(i8(Signed(raw)))\n}\n"
	os.write_file(path, wide)!
	bad_wide := os.exec([@VEXE, 'run', path])
	assert bad_wide.exit_code != 0 && bad_wide.output.contains('outside integer range'), bad_wide.output
}
