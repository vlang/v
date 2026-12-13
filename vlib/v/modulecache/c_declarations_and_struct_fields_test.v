module modulecache

import os
import v.flat
import v.parser
import v.pref
import v.types

fn test_gnu_extension_typedefs_and_declarations_remain_replicable() ! {
	source := '__extension__ typedef struct {
    long long quot;
    long long rem;
} GnuDiv;
__extension__ /* a declaration marker */ __extension__
typedef unsigned long long GnuBuffer[22];
__extension__ extern long long gnu_result(GnuDiv value);
'
	header := declaration_header(source)
	assert header == source
	assert c_source_is_replicable(source)
	declared_types := c_source_type_declarations(source)
	assert declared_types.contains('GnuDiv')
	assert declared_types.contains('GnuBuffer')
	assert !declared_types.contains('gnu_result')
	cc := os.find_abs_path_of_executable('cc') or { return }
	dir := os.join_path(os.vtmp_dir(), 'gnu_extension_declarations_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'declarations.c')
	os.write_file(path, header + 'GnuDiv value;\nGnuBuffer buffer;\n')!
	checked := os.exec([cc, '-std=c99', '-pedantic-errors', '-fsyntax-only', path])
	assert checked.exit_code == 0, checked.output
}

fn test_gnu_extension_definitions_and_static_state_are_not_replicable() {
	for source in ['__extension__ int exported(void) { return 1; }\n', '__extension__ int state = 1;\n',
		'__extension__ static int state;\n',
		'__extension__ static inline int counter(void) { static int n; return ++n; }\n'] {
		assert !c_source_is_replicable(source), source
	}
}

fn test_gnu_extension_identifier_prefix_is_preserved() {
	source := 'typedef int __extension__type;\n__extension__type value = 1;\n'
	header := declaration_header(source)
	assert header.contains('extern __extension__type value;')
	assert !c_source_is_replicable(source)
}

fn test_c_struct_source_metadata_preserves_escaped_source_paths() {
	native_source := "C:\\project files\\quoted's\\native.c.v"
	owned_source := '/project/line\nbreak/owned.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.parse_text(native_source, 'module binding\npub struct C.Native {}\n')
	a := p.parse_text(owned_source, 'module binding\npub struct C.Owned {}\npub struct Ordinary {}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	header := module_header_with_const_order(a, &tc, 'binding', '/project', map[string]string{},
		[]string{})
	sources := header_c_struct_sources(header)
	assert sources.len == 2
	assert sources['C.Native'] == native_source
	assert sources['C.Owned'] == owned_source
	assert header.split_into_lines().filter(it.starts_with(c_struct_source_marker)).len == 2
}

fn header_c_struct_sources_by_lines(header string) map[string]string {
	mut sources := map[string]string{}
	for line in header.split_into_lines() {
		if !line.starts_with(c_struct_source_marker) {
			continue
		}
		entry := line[c_struct_source_marker.len..]
		name := entry.all_before(' ')
		source := entry.all_after(' ')
		if name.starts_with('C.') && source.len > 0 && source != entry {
			sources[name] = cached_unescape_v_string(source)
		}
	}
	return sources
}

fn test_c_struct_source_metadata_is_read_from_marker_lines_only() {
	marker := c_struct_source_marker
	header := 'module m\r\n${marker}C.A ${escape_v_string('a.v')}\r\nx ${marker}C.B b.v\n' +
		'${marker}C.C ${escape_v_string('c.v')}\r${marker}Ordinary o.v\n${marker}C.E\n' +
		'${marker}${marker}C.F f.v\n\n${marker}C.D ${escape_v_string('d.v')}'
	sources := header_c_struct_sources(header)
	assert sources == header_c_struct_sources_by_lines(header)
	assert sources.keys() == ['C.A', 'C.C', 'C.D']
	assert sources['C.D'] == 'd.v'
	assert header_c_struct_sources('') == map[string]string{}
	assert header_c_struct_sources(marker) == map[string]string{}
}

// A header spells out the anonymous structs of the declarations it writes: the
// names the parser makes up for them have no declaration a dependent could read.
fn test_header_spells_out_anonymous_struct_types() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_anonymous_aggregates_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'source.v')
	os.write_file(source, 'module foo

pub fn bar(params struct { name string }) string {
	return params.name
}

pub struct Holder {
pub:
	inner struct {
		count int = 3
		nested struct { flag bool }
	}
}
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut source_cache := map[string]string{}
	sources := anonymous_aggregate_sources(a, mut source_cache)
	mut texts := []string{}
	for node in a.nodes {
		if node.kind == .fn_decl && node.value == 'bar' {
			texts << fn_text(a, 'foo', node, false, []string{}, true)
		} else if node.kind == .struct_decl && node.value == 'Holder' {
			texts << struct_text(a, node, []string{}, true)
		}
	}
	assert texts.len == 2
	mut spelled := []string{}
	for text in texts {
		assert text.contains('AnonStruct_'), text
		spelled << spell_anonymous_aggregates(text, sources)
	}
	assert spelled[0].contains('params struct { name string }'), spelled[0]
	assert !spelled[0].contains('AnonStruct_'), spelled[0]
	assert spelled[1].contains('count int = 3'), spelled[1]
	assert spelled[1].contains('nested struct { flag bool }'), spelled[1]
	assert !spelled[1].contains('AnonStruct_'), spelled[1]
	header := os.join_path(root, 'cached.vh')
	os.write_file(header, 'module foo\n\n' + spelled.join('\n\n') + '\n')!
	mut cached_parser := parser.Parser.new(pref.new_preferences())
	cached_parser.parse_file(header)
	assert cached_parser.diagnostics.len == 0, cached_parser.diagnostics.str()
}

fn test_anonymous_aggregate_names_are_replaced_as_whole_names() {
	sources := {
		'AnonStruct_x_1': 'struct { a int }'
	}
	assert spell_anonymous_aggregates('fn f(a AnonStruct_x_1, b AnonStruct_x_10) []AnonStruct_x_1',
		sources) == 'fn f(a struct { a int }, b AnonStruct_x_10) []struct { a int }'
	assert spell_anonymous_aggregates('MyAnonStruct_x_1', sources) == 'MyAnonStruct_x_1'
}

fn test_cached_struct_fields_preserve_named_types_embeds_and_attributes() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_struct_fields_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'source.v')
	os.write_file(source, 'module fields
pub struct Base { value int }
pub struct Fields {
	Base
	tagged int @[Tag("first", active: true); Tag("second", active: false)]
pub mut:
	i64 i64 @[json: "number"]
	string string @[deprecated: "use text"]
	bool bool
	u64 u64
	f32 f32
	f64 f64
	int int
	i8 i8
	u8 u8
	i16 i16
}
struct Private { string string }
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut headers := []string{}
	mut fields := []flat.Node{}
	for node in a.nodes {
		if node.kind == .struct_decl {
			headers << struct_text(a, node, []string{}, true)
		} else if node.kind == .field_decl {
			fields << node
		}
	}
	assert fields.len == 14
	header := os.join_path(root, 'cached.vh')
	os.write_file(header, 'module fields\n' + headers.join('\n'))!
	mut cached_parser := parser.Parser.new(pref.new_preferences())
	cached := cached_parser.parse_file(header)
	assert cached_parser.diagnostics.len == 0, cached_parser.diagnostics.str()
	mut index := 0
	for node in cached.nodes {
		if node.kind != .field_decl { continue }
		original := fields[index]
		assert node.value == original.value
		assert node.typ == original.typ
		assert node.generic_params() == original.generic_params()
		assert node.attribute_kinds_id() == original.attribute_kinds_id()
		index++
	}
	assert index == fields.len
}
