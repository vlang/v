module json2

// Reference copy of the original recursive move_pos, used only on short inputs
// to verify the iterative implementation preserves exact pos/line/col.
fn ref_move_pos(mut s Scanner, include_space bool, include_newlines bool) {
	s.pos++
	if s.pos < s.text.len {
		if include_newlines && s.text[s.pos] in newlines {
			s.line++
			s.col = 0
			if s.text[s.pos] == `\r` && s.pos + 1 < s.text.len && s.text[s.pos + 1] == `\n` {
				s.pos++
			}
			for s.pos < s.text.len && s.text[s.pos] in newlines {
				ref_move(mut s)
			}
		} else if include_space && s.text[s.pos] == ` ` {
			s.pos++
			s.col++
			for s.pos < s.text.len && s.text[s.pos] == ` ` {
				ref_move(mut s)
			}
		}
	} else {
		s.col++
	}
}

fn ref_move(mut s Scanner) {
	ref_move_pos(mut s, true, true)
}

fn test_move_pos_iterative_matches_recursive() {
	pieces := [' ', '\n', '\r', '\r\n', '\t', 'x']
	for a in pieces {
		for b in pieces {
			for c in pieces {
				input := a + b + c
				for include_space in [true, false] {
					mut got := new_scanner(input)
					mut want := new_scanner(input)
					got.move_pos(include_space, true)
					ref_move_pos(mut want, include_space, true)
					assert got.pos == want.pos && got.line == want.line && got.col == want.col, 'input=${input} space=${include_space}'
				}
			}
		}
	}
}
