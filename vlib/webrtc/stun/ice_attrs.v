module stun

// The attributes in this file are defined by ICE (RFC 8445 section 7 and
// RFC 5245 before it) but are carried in STUN messages, so they belong with the
// STUN codec rather than with the agent.

// priority returns the PRIORITY attribute: the priority the sender would assign
// to a peer-reflexive candidate learned from this check.
pub fn (m &Message) priority() !u32 {
	attr := m.get(attr_priority) or {
		return AttributeNotFoundError{
			typ: attr_priority
		}
	}
	if attr.value.len != 4 {
		return DecodeError{
			reason: .bad_value
			detail: 'PRIORITY is ${attr.value.len} bytes, expected 4'
		}
	}
	return (u32(attr.value[0]) << 24) | (u32(attr.value[1]) << 16) | (u32(attr.value[2]) << 8) | u32(attr.value[3])
}

// add_priority appends a PRIORITY attribute.
pub fn (mut m Message) add_priority(priority u32) {
	m.add(attr_priority, [u8(priority >> 24), u8(priority >> 16), u8(priority >> 8), u8(priority)])
}

// has_use_candidate reports whether the USE-CANDIDATE flag is present. The
// controlling agent sets it on the check for the pair it has selected.
pub fn (m &Message) has_use_candidate() bool {
	return m.has(attr_use_candidate)
}

// add_use_candidate appends the USE-CANDIDATE flag, which carries no value.
pub fn (mut m Message) add_use_candidate() {
	m.add(attr_use_candidate, []u8{})
}

// ice_controlling returns the tiebreaker from an ICE-CONTROLLING attribute.
pub fn (m &Message) ice_controlling() !u64 {
	return m.tiebreaker(attr_ice_controlling)
}

// ice_controlled returns the tiebreaker from an ICE-CONTROLLED attribute.
pub fn (m &Message) ice_controlled() !u64 {
	return m.tiebreaker(attr_ice_controlled)
}

fn (m &Message) tiebreaker(typ u16) !u64 {
	attr := m.get(typ) or {
		return AttributeNotFoundError{
			typ: typ
		}
	}
	if attr.value.len != 8 {
		return DecodeError{
			reason: .bad_value
			detail: '${attr_name(typ)} is ${attr.value.len} bytes, expected 8'
		}
	}
	mut v := u64(0)
	for b in attr.value {
		v = (v << 8) | u64(b)
	}
	return v
}

// add_ice_controlling appends the ICE-CONTROLLING attribute with the agent's
// tiebreaker value. Both agents include their role attribute on every check so
// that a role conflict is detected on the first exchange rather than after a
// timeout.
pub fn (mut m Message) add_ice_controlling(tiebreaker u64) {
	m.add(attr_ice_controlling, encode_u64(tiebreaker))
}

// add_ice_controlled appends the ICE-CONTROLLED attribute.
pub fn (mut m Message) add_ice_controlled(tiebreaker u64) {
	m.add(attr_ice_controlled, encode_u64(tiebreaker))
}

fn encode_u64(v u64) []u8 {
	mut out := []u8{len: 8}
	for i in 0 .. 8 {
		out[i] = u8(v >> (56 - i * 8))
	}
	return out
}
