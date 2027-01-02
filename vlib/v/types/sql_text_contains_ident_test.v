module types

fn test_sql_text_contains_ident_looks_into_interpolated_values() {
	text := r"select from User where name == '\20;ada\20;${greet(user.name)}\2c;${n\20;+\20;1}' && id == key"
	for name in ['key', 'user', 'greet', 'n'] {
		assert sql_text_contains_ident(text, name), name
	}
	for name in ['', 'ada', 'use', 'c'] {
		assert !sql_text_contains_ident(text, name), name
	}
}
