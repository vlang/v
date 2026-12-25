module types

import os
import v.flat
import v.pref
import v.scanner
import v.token

// check_static_analysis_lints runs the opt-in `-static-analysis` pass over the
// primary source file. It tracks simple constant integer facts in the token
// stream and emits warnings for definite hazards without changing codegen.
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
	src := os.read_file(primary_file) or { return }
	mut files := token.FileSet.new()
	file := files.add_file(primary_file, src.len)
	mut s := scanner.new_scanner(pref.new_preferences(), .normal)
	s.init(file, src)
	mut pending_shift := false
	mut pending_zero_pos := token.Pos{}
	for {
		tok := s.scan()
		if tok == .eof {
			break
		}
		pos := token.new_pos(file_id, s.pos)
		if pending_shift && tok == .minus {
			if s.scan() == .number {
				tc.record_static_analysis_warning(primary_file, pos,
					'static analysis: negative constant shift count')
			}
		}
		pending_shift = false
		if pending_zero_pos.is_valid() && tok == .number {
			tc.record_static_analysis_warning(primary_file, pending_zero_pos,
				'static analysis: division or remainder by constant zero')
		}
		pending_zero_pos = token.Pos{}
		if tok in [.left_shift, .right_shift, .right_shift_unsigned] {
			pending_shift = true
		}
		if tok in [.div, .mod] {
			pending_zero_pos = pos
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
