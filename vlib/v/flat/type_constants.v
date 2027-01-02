module flat

// type_constant_marker joins the name of a type constant and its type in the name of the
// module constant that holds it, e.g. `max_age@of@User` for `const User.max_age = 150`.
// `@` cannot appear inside a source identifier, so no other constant can have that name.
// The constant comes first because a capitalized identifier names a type.
pub const type_constant_marker = '@of@'

// type_metadata_members lists what `T.member` reads from the compile-time metadata of a
// type. A type constant cannot have such a name.
pub const type_metadata_members = ['element_type', 'idx', 'indirections', 'key_type', 'name',
	'payload_type', 'pointee_type', 'typ', 'unaliased_typ', 'value_type', 'variant_types']

// encode_type_constant_name returns the name of the module constant that holds the
// constant `name` of the type `owner`. A qualified owner, `mod.User`, gives the qualified
// name `mod.max_age@of@User`.
pub fn encode_type_constant_name(owner string, name string) string {
	if dot := owner.last_index('.') {
		return '${owner[..dot + 1]}${name}${type_constant_marker}${owner[dot + 1..]}'
	}
	return '${name}${type_constant_marker}${owner}'
}

// decode_type_constant_name recovers the type and the constant from an encoded name.
pub fn decode_type_constant_name(name string) ?(string, string) {
	marker := name.index(type_constant_marker) or { return none }
	owner_start := marker + type_constant_marker.len
	name_start := if dot := name[..marker].last_index('.') { dot + 1 } else { 0 }
	if name_start == marker || owner_start >= name.len {
		return none
	}
	return name[..name_start] + name[owner_start..], name[name_start..marker]
}

// display_type_constants replaces the encoded type constant names in `text` with their
// source spelling, so that diagnostics show `User.max_age`.
pub fn display_type_constants(text string) string {
	return spell_type_constants(text, map[string]bool{}, true)
}

// type_constants_in_source_spelling is display_type_constants for the unqualified encoded
// names in `known`: a generated V source also holds string literals.
pub fn type_constants_in_source_spelling(text string, known map[string]bool) string {
	return spell_type_constants(text, known, false)
}

fn spell_type_constants(text string, known map[string]bool, all bool) string {
	mut marker := text.index(type_constant_marker) or { return text }
	mut out := []u8{cap: text.len}
	mut copied := 0
	for {
		mut start := marker
		for start > copied && is_named_variant_ident_char(text[start - 1]) {
			start--
		}
		owner_start := marker + type_constant_marker.len
		mut end := owner_start
		for end < text.len && is_named_variant_ident_char(text[end]) {
			end++
		}
		out << text[copied..start].bytes()
		if start < marker && owner_start < end && (all || text[start..end] in known) {
			out << text[owner_start..end].bytes()
			out << `.`
			out << text[start..marker].bytes()
		} else {
			out << text[start..end].bytes()
		}
		copied = end
		marker = text.index_after(type_constant_marker, end) or { break }
	}
	out << text[copied..].bytes()
	return out.bytestr()
}
