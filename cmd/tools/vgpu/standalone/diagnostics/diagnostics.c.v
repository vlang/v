module diagnostics

fn C.vg_report(offset int, message &char)

// diagnose reports a device error at its source position.
pub fn diagnose(code int, pos int) {
	if code == 1 { C.vg_report(pos, c'invalid token or unterminated literal') }
	if code == 2 { C.vg_report(pos, c'invalid module or function declaration') }
	if code == 3 { C.vg_report(pos, c'unsupported signature') }
	if code == 4 { C.vg_report(pos, c'duplicate function') }
	if code == 5 { C.vg_report(pos, c'missing fn main()') }
	if code == 6 { C.vg_report(pos, c'unbalanced braces') }
	if code == 7 { C.vg_report(pos, c'unsupported statement') }
	if code == 8 { C.vg_report(pos, c'expected an integer expression') }
	if code == 9 { C.vg_report(pos, c'unknown name') }
	if code == 10 { C.vg_report(pos, c'invalid call arguments') }
	if code == 11 { C.vg_report(pos, c'compiler capacity exceeded') }
	if code == 12 { C.vg_report(pos, c'expected a return value') }
	if code == 13 { C.vg_report(pos, c'invalid assignment') }
	if code == 14 { C.vg_report(pos, c'expected a comparison') }
	if code == 15 { C.vg_report(pos, c'unsupported string literal') }
	if code == 16 { C.vg_report(pos, c'cannot load imported module') }
	if code == 17 { C.vg_report(pos, c'integer literal out of range') }
	if code == 18 { C.vg_report(pos, c'type mismatch') }
	if code == 19 { C.vg_report(pos, c'expected matching propagation or an or block') }
	if code == 20 { C.vg_report(pos, c'cyclic constant initializer') }
	if code == 21 { C.vg_report(pos, c'call requires an unsafe block') }
	if code == 22 { C.vg_report(pos, c'unsupported floating-point literal') }
	if code == 23 { C.vg_report(pos, c'cannot redeclare a built-in type') }
	if code == 24 { C.vg_report(pos, c'cannot load embedded file') }
	if code == 25 { C.vg_report(pos, c'unsupported embedded string') }
}
