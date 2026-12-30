module yaml

fn (a Any) value_(current Any, key []string) ?Any {
	if key.len == 0 {
		return none
	}
	k, indices, valid := parse_array_key(key[0])
	if !valid {
		return none
	}
	mut value := current
	if current is map[string]Any {
		value = current[k] or { return none }
	} else if k != '' {
		return none
	}
	for index in indices {
		if value is []Any {
			value = value[index] or { return none }
		} else {
			return none
		}
	}

	if key.len <= 1 {
		return value
	}
	return match value {
		[]Any, map[string]Any { a.value_(value, key[1..]) }
		else { none }
	}
}

fn parse_dotted_key(key string) ![]string {
	mut out := []string{}
	mut buf := ''
	mut in_string := false
	mut delimiter := u8(` `)
	for ch in key {
		if ch in [`"`, `'`] {
			if !in_string {
				delimiter = ch
				in_string = true
				continue
			}
			if ch == delimiter {
				in_string = false
				if buf != '' {
					out << buf
				}
				buf = ''
				delimiter = ` `
				continue
			}
		}
		buf += ch.ascii_str()
		if !in_string && ch == `.` {
			buf = buf[..buf.len - 1]
			if buf != '' {
				out << buf
			}
			buf = ''
		}
	}
	if buf != '' {
		out << buf
	}
	if in_string {
		return error('yaml: missing closing string delimiter `${delimiter.ascii_str()}`')
	}
	return out
}

// parse_array_key separates the array indices from the key, `servers[0][1]` gives `servers` and `[0, 1]`.
fn parse_array_key(key string) (string, []int, bool) {
	mut indices := []int{}
	mut rest := key
	for rest.contains('[') {
		rest = rest.all_after('[')
		close := rest.index(']') or { return key, []int{}, false }
		index_text := rest[..close]
		if index_text == '' {
			return key, []int{}, false
		}
		for ch in index_text {
			if ch < `0` || ch > `9` {
				return key, []int{}, false
			}
		}
		indices << index_text.int()
		rest = rest[close + 1..]
	}
	return key.all_before('['), indices, true
}
