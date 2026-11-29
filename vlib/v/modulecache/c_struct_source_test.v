module modulecache

import v.parser
import v.pref
import v.types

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
