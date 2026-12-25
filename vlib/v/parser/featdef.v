module parser

import v.flat

// parse_featdef skips a `$featdef NAME` or `$featdef NAME = EXPR` directive.
// Feature declarations are collected before parsing by the driver so all files
// in the compilation share one race-free registry on preferences.
fn (mut p Parser) parse_featdef(_dollar_start int) flat.NodeId {
	p.next() // skip featdef
	line_end := p.s.src.index_after('\n', p.tok_pos) or { p.s.src.len }
	for p.tok_pos < line_end && p.tok != .eof {
		p.next()
	}
	return flat.empty_node
}
