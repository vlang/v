module types

import os

fn test_refined_range_normalizes_zero_bounds() {
	for text in ['-5..-0', '-0..0', '-00..+0', '-0_0..5', '-1<..<1'] {
		bound := parse_refined_range(text) or { panic(text) }
		assert bound.contains_value(false, '0'), text
		assert bound.contains_value(true, '0'), text
	}
}

fn test_refined_open_integer_ranges() {
	for text in ['1<..<2', '-2<..<-1', '-1<..<-0', '-0<..<1', '99<..<100', '-100<..<-99',
		'18446744073709551614<..<18446744073709551615', '-9223372036854775808<..<-9223372036854775807'] {
		if _ := parse_refined_range(text) {
			assert false, text
		}
	}
	for text in ['1<..2', '2..<3', '1<..<3', '-3<..<-1', '99<..<101',
		'18446744073709551613<..<18446744073709551615'] {
		_ := parse_refined_range(text) or { panic(text) }
	}
}

fn test_refined_struct_field_rejects_implicit_out_of_range_zero() {
	root := os.join_path(os.vtmp_dir(), 'refined_zero_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	common := "@[range: '1..10']
type Port = u16
fn Port.from(value u16) !Port {
	if value < 1 || value > 10 { return error('bad port') }
	return Port(value)
}
struct Server {
	port Port
}
struct DefaultServer {
	port Port = Port(2)
}
"
	os.write_file(source, common + '\nfn main() { _ = Server{} }\n')!
	rejected := os.exec([@VEXE, '-check', source])
	assert rejected.exit_code != 0, rejected.output
	assert rejected.output.contains('field `Server.port` must be initialized'), rejected.output
	os.write_file(source, common + '\nfn main() { _ = Server{port: Port(1)}\n _ = DefaultServer{} }\n')!
	accepted := os.exec([@VEXE, '-check', source])
	assert accepted.exit_code == 0, accepted.output
	// Implicit zero elements are the same bypass outside struct fields.
	os.write_file(source, common + '\nfn main() { _ = []Port{len: 3} }\n')!
	array_rejected := os.exec([@VEXE, '-check', source])
	assert array_rejected.exit_code != 0, array_rejected.output
	assert array_rejected.output.contains('zero value is outside the range of `Port`'), array_rejected.output
	os.write_file(source, common + '\nfn main() { _ = [3]Port{} }\n')!
	fixed_rejected := os.exec([@VEXE, '-check', source])
	assert fixed_rejected.exit_code != 0, fixed_rejected.output
	assert fixed_rejected.output.contains('zero value is outside the range of `Port`'), fixed_rejected.output
	os.write_file(source, common + "\nfn main() { m := map[string]Port{}\n_ = m['k'] }\n")!
	map_rejected := os.exec([@VEXE, '-check', source])
	assert map_rejected.exit_code != 0, map_rejected.output
	assert map_rejected.output.contains('zero value is outside the range of `Port`'), map_rejected.output
	os.write_file(source, common + "\nfn main() { m := map[string]Port{}\n_ = m['k'] or { Port(1) } }\n")!
	map_accepted := os.exec([@VEXE, '-check', source])
	assert map_accepted.exit_code == 0, map_accepted.output
}

fn test_refined_alias_chain_must_narrow_its_base_range() {
	root := os.join_path(os.vtmp_dir(), 'refined_nested_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "@[range: '0..100']
type Inner = i16
@[range: '0..200']
type Outer = Inner
fn main() {}
")!
	rejected := os.exec([@VEXE, '-check', source])
	assert rejected.exit_code != 0, rejected.output
	assert rejected.output.contains('must be within the range of `Inner`'), rejected.output
	os.write_file(source, "@[range: '0..200']
type Wide = i16
@[range: '0..100']
type Narrow = Wide
fn main() {}
")!
	accepted := os.exec([@VEXE, '-check', source])
	assert accepted.exit_code == 0, accepted.output
}

fn test_refined_generic_instantiation_rejects_casts_to_the_type_param() {
	root := os.join_path(os.vtmp_dir(), 'refined_generic_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	common := "@[range: '1..10']
type Port = u16
fn convert[T](value u16) T {
	return T(value)
}
fn identity[T](value T) T {
	return value
}
"
	os.write_file(source, common + 'fn main() { _ = convert[Port](11) }\n')!
	rejected := os.exec([@VEXE, '-check', source])
	assert rejected.exit_code != 0, rejected.output
	assert rejected.output.contains('casts `T` to the refined type `Port`'), rejected.output
	os.write_file(source, common + 'fn main() { _ = identity[Port](Port(5)) }\n')!
	accepted := os.exec([@VEXE, '-check', source])
	assert accepted.exit_code == 0, accepted.output
	os.write_file(source, common + 'fn unchecked[T](value u16) T {
	return unsafe { T(value) }
}
fn main() { _ = unchecked[Port](11) }
')!
	unsafe_accepted := os.exec([@VEXE, '-check', source])
	assert unsafe_accepted.exit_code == 0, unsafe_accepted.output
}
