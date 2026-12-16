module user

fn test_parse_uid_unsigned_boundaries() {
	for uid in ['0', '2147483647', '2147483648', '4294967295'] {
		value := parse_uid(uid)!
		assert value.str() == uid
	}
	for uid in ['4294967296', '18446744073709551616'] {
		if _ := parse_uid(uid) {
			assert false, uid
		}
	}
}

fn repeated_lookup(expected User) bool {
	for _ in 0 .. 16 {
		by_name := lookup(expected.username) or { return false }
		by_id := lookup_id(expected.uid) or { return false }
		if by_name != expected || by_id != expected {
			return false
		}
	}
	return true
}

fn test_concurrent_user_lookups() {
	u := current()!
	if u.gid == '' {
		return
	}
	// Use different records to detect cross-thread mixing when both accounts exist.
	other_name := if u.uid == '0' { 'nobody' } else { 'root' }
	other := lookup(other_name) or { u }
	mut workers := []thread bool{}
	for _ in 0 .. 2 {
		workers << spawn repeated_lookup(u)
		workers << spawn repeated_lookup(other)
	}
	for ok in workers.wait() {
		assert ok
	}
}
