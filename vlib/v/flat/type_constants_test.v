module flat

fn test_type_constant_name_round_trip() {
	for owner, encoded in {
		'User':         'max_age@of@User'
		'mod.User':     'mod.max_age@of@User'
		'pkg.mod.User': 'pkg.mod.max_age@of@User'
	} {
		assert encode_type_constant_name(owner, 'max_age') == encoded
		decoded_owner, name := decode_type_constant_name(encoded) or { panic('invalid encoding') }
		assert decoded_owner == owner
		assert name == 'max_age'
	}
	for name in ['max_age', 'mod.max_age', '@of@User', 'mod.@of@User', 'max_age@of@'] {
		if _, _ := decode_type_constant_name(name) {
			assert false, name
		}
	}
}

fn test_display_type_constants() {
	assert display_type_constants('unused constant `max_age`') == 'unused constant `max_age`'
	assert display_type_constants('`mod.max_age@of@User` and `b@of@A`') == '`mod.User.max_age` and `A.b`'
}

fn test_type_constants_in_source_spelling_keeps_unknown_names() {
	text := "const b@of@A = 'x@of@Y'\nconst c@of@A2 = b@of@A"
	shown := type_constants_in_source_spelling(text, fn (name string) bool {
		return name in ['b@of@A', 'c@of@A2']
	})
	assert shown == "const A.b = 'x@of@Y'\nconst A2.c = A.b"
}
