module scanner

// packed_array_length reads the fields after the first field name, stopping
// on the closing brace. Callers probe a copy so ordinary array initializers
// and function bodies following a return type are left untouched.
pub fn (mut s Scanner) packed_array_length(fixed_len string) ?string {
	mut count := fixed_len
	mut packed := false
	for {
		field := s.lit
		if s.scan() != .colon { return none }
		match field {
			'packed' {
				if packed || s.scan() != .key_true { return none }
				packed = true
			}
			'len' {
				if count != '' || s.scan() != .number { return none }
				count = s.lit
			}
			else { return none }
		}
		mut tok := s.scan()
		if tok in [.comma, .semicolon] { tok = s.scan() }
		if tok == .rcbr { break }
		if tok != .name { return none }
	}
	if !packed || count == '' { return none }
	return count
}
