module errors

import os
import v.ansi
import v.flat
import v.token

struct HeaderOriginFixture {
	root   string
	header string
	source string
}

fn header_origin_fixture() HeaderOriginFixture {
	root := os.join_path(os.vtmp_dir(), 'errors_header_origin_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	fixture := HeaderOriginFixture{
		root:   root
		header: os.join_path(root, 'point.vh')
		source: os.join_path(root, 'point.v')
	}
	// The header carries a member the source does not, so a mapped position
	// cannot be mistaken for the header's own line.
	os.write_file(fixture.header, 'module point\n\npub struct Point {\n\tz int\n\tx int\n\ty int\n}\n') or {
		panic(err)
	}
	os.write_file(fixture.source, 'module point\n\npub struct Point {\n\tx int\n\ty int\n}\n') or {
		panic(err)
	}
	return fixture
}

fn header_origin_file(fixture HeaderOriginFixture) &token.File {
	header_source := os.read_file(fixture.header) or { panic(err) }
	mut files := token.FileSet.new()
	mut file := files.add_file(fixture.header, header_source.len)
	file.index_lines(header_source)
	return file
}

fn test_cached_header_origin_maps_a_declaration_to_its_source() {
	fixture := header_origin_fixture()
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	header_source := os.read_file(fixture.header) or { panic(err) }
	file := header_origin_file(fixture)
	mut a := &flat.FlatAst{
		cached_header_module_sources: {
			fixture.header: [fixture.source]
		}
	}
	offset := header_source.index('struct Point') or { panic('no declaration') }
	origin := cached_header_origin(a, file, token.new_span(1, offset, offset + 'struct'.len)) or {
		panic('no origin for the declaration')
	}
	assert origin.file.name == fixture.source
	position := origin.file.position(origin.pos)
	assert position.line == 3
	assert position.column == 5
}

fn test_cached_header_origin_maps_a_member_to_its_source() {
	fixture := header_origin_fixture()
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	header_source := os.read_file(fixture.header) or { panic(err) }
	file := header_origin_file(fixture)
	mut a := &flat.FlatAst{
		cached_header_module_sources: {
			fixture.header: [fixture.source]
		}
	}
	offset := header_source.index('x int') or { panic('no member') }
	origin := cached_header_origin(a, file, token.new_span(1, offset, offset + 'x int'.len)) or {
		panic('no origin for the member')
	}
	assert origin.file.name == fixture.source
	position := origin.file.position(origin.pos)
	assert position.line == 4
	assert position.column == 2
}

fn test_cached_header_origin_gives_none_for_unmapped_positions() {
	fixture := header_origin_fixture()
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	header_source := os.read_file(fixture.header) or { panic(err) }
	file := header_origin_file(fixture)
	mut a := &flat.FlatAst{
		cached_header_module_sources: {
			fixture.header: [fixture.source]
		}
	}
	// `z int` is declared in the header only.
	z := header_source.index('z int') or { panic('no z') }
	if _ := cached_header_origin(a, file, token.new_span(1, z, z + 'z int'.len)) {
		assert false, 'z int has no source declaration'
	}
	// A position past the end of the header is not in it.
	if _ := cached_header_origin(a, file, token.new_pos(1, header_source.len + 10)) {
		assert false, 'a position past the header has no origin'
	}
	// A header that no module was parsed from has no source to map to.
	mut unknown := &flat.FlatAst{}
	x := header_source.index('x int') or { panic('no x') }
	if _ := cached_header_origin(unknown, file, token.new_span(1, x, x + 'x int'.len)) {
		assert false, 'an unknown header has no origin'
	}
}

fn test_cached_header_origin_gives_none_without_a_declaration_or_member_key() {
	fixture := header_origin_fixture()
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	mut files := token.FileSet.new()
	// A body line with no declaration line before it has no declaration key.
	blank_header := os.join_path(fixture.root, 'blank.vh')
	blank_source := '\n\tx int\n'
	os.write_file(blank_header, blank_source) or { panic(err) }
	mut blank_file := files.add_file(blank_header, blank_source.len)
	blank_file.index_lines(blank_source)
	mut a := &flat.FlatAst{
		cached_header_module_sources: {
			blank_header: [fixture.source]
		}
	}
	if _ := cached_header_origin(a, blank_file, token.new_pos(1, 2)) {
		assert false, 'a body line without a declaration has no origin'
	}
	// A whitespace-only line in a body has no member key.
	member_header := os.join_path(fixture.root, 'member.vh')
	member_source := 'pub struct P {\n  \n}\n'
	os.write_file(member_header, member_source) or { panic(err) }
	mut member_file := files.add_file(member_header, member_source.len)
	member_file.index_lines(member_source)
	a.cached_header_module_sources[member_header] = [fixture.source]
	if _ := cached_header_origin(a, member_file, token.new_pos(1, 15)) {
		assert false, 'a blank member line has no origin'
	}
}

fn test_formatted_error_reports_a_cached_header_position_in_its_source() {
	fixture := header_origin_fixture()
	defer {
		os.rmdir_all(fixture.root) or {}
		ansi.set_colors_enabled(true)
	}
	header_source := os.read_file(fixture.header) or { panic(err) }
	file := header_origin_file(fixture)
	a := &flat.FlatAst{
		source_files:                 {
			1: file
		}
		cached_header_module_sources: {
			fixture.header: [fixture.source]
		}
	}
	ansi.set_colors_enabled(false)
	offset := header_source.index('x int') or { panic('no x') }
	output := formatted_error('error:', 'bad member', a, flat.empty_node,
		token.new_span(1, offset, offset + 'x int'.len))
	location := '${relative_error_path(fixture.source)}:4:2:'
	assert output == '${location} error: bad member
    2 | 
    3 | pub struct Point {
    4 |     x int
      |     ~~~~~
    5 |     y int
    6 | }', output
	// A member with no source declaration is reported where the header has it.
	z := header_source.index('z int') or { panic('no z') }
	header_output := formatted_error('error:', 'header only', a, flat.empty_node,
		token.new_span(1, z, z + 'z int'.len))
	assert header_output.starts_with('${relative_error_path(fixture.header)}:4:2: error: header only\n'), header_output
}

fn test_formatted_error_uses_a_node_position_when_the_pos_is_invalid() {
	fixture := header_origin_fixture()
	defer {
		os.rmdir_all(fixture.root) or {}
		ansi.set_colors_enabled(true)
	}
	ansi.set_colors_enabled(false)
	header_source := os.read_file(fixture.header) or { panic(err) }
	source_source := os.read_file(fixture.source) or { panic(err) }
	header := header_origin_file(fixture)
	mut files := token.FileSet.new()
	mut source_file := files.add_file(fixture.source, source_source.len)
	source_file.index_lines(source_source)
	x := header_source.index('x int') or { panic('no x') }
	a := &flat.FlatAst{
		source_files:                 {
			1: header
			2: source_file
		}
		nodes:                        [
			flat.Node{
				pos: token.new_pos(2, 0)
			},
			flat.Node{
				pos: token.new_span(1, x, x + 'x int'.len)
			},
			flat.Node{
				pos: token.new_pos(9, 0)
			},
		]
		template_actions:             {
			2: 'show'
		}
		cached_header_module_sources: {
			fixture.header: [fixture.source]
		}
	}
	// The node path applies the veb action of its file.
	action_output := formatted_error('error:', 'msg', a, flat.NodeId(0), token.Pos{})
	assert action_output.contains('(veb action: show)'), action_output
	// A node in a cached header is reported in the source it stands for.
	header_output := formatted_error('error:', 'msg', a, flat.NodeId(1), token.Pos{})
	assert header_output.starts_with('${relative_error_path(fixture.source)}:4:2:'), header_output
	// A node whose file is unknown falls back to the one-line message.
	assert formatted_error('error:', 'msg', a, flat.NodeId(2), token.Pos{}) ==
		formatted_message('error:', 'msg')
}

fn test_template_call_positions_stops_on_a_cycle() {
	a := &flat.FlatAst{
		template_call_sites: {
			1: token.new_pos(2, 0)
			2: token.new_pos(1, 0)
		}
	}
	positions := template_call_positions(a, token.new_pos(1, 0))
	assert positions.len == 2
	assert positions[0].id == 2
	assert positions[1].id == 1
}
