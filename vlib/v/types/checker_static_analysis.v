module types

import os
import v.flat
import v.token

// check_static_analysis_lints runs the opt-in `-static-analysis` pass over the
// primary source file. Inspect checked integer operators so array appends and
// overloaded operators are never treated as shifts or division.
pub fn (mut tc TypeChecker) check_static_analysis_lints(primary_file string) {
	mut file_id := -1
	for id, file in tc.a.source_files {
		if os.real_path(file.name) == primary_file {
			file_id = id
			break
		}
	}
	if file_id < 0 {
		return
	}
	for node in tc.a.nodes {
		if node.kind != .infix || node.children_count != 2 || node.pos.id != file_id
			|| node.op !in [.div, .mod, .left_shift, .right_shift, .right_shift_unsigned] {
			continue
		}
		rhs := tc.a.child(&node, 1)
		literal := tc.integer_literal_source(rhs) or { continue }
		magnitude := v_uint_literal_value(literal.trim_left('+- ')) or { continue }
		if !unalias_type(tc.resolve_type(tc.a.child(&node, 0))).is_integer() {
			continue
		}
		pos := tc.a.nodes[int(rhs)].pos
		if node.op in [.div, .mod] {
			if magnitude == 0 {
				tc.record_static_analysis_warning(primary_file, pos,
					'static analysis: division or remainder by constant zero')
			}
		} else if literal.starts_with('-') && magnitude != 0 {
			tc.record_static_analysis_warning(primary_file, pos,
				'static analysis: negative constant shift count')
		}
	}
}

fn (mut tc TypeChecker) record_static_analysis_warning(file string, pos token.Pos, msg string) {
	tc.notices << TypeError{
		msg:      msg
		kind:     .assignment_mismatch
		node:     flat.NodeId(0)
		file:     file
		pos:      pos
		severity: 'warning:'
	}
}
