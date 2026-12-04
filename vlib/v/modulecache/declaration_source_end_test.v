module modulecache

// The quote of a lifetime (`&'a T`, `get['a]()`) must not be read as the start of a
// string, or the declaration ends in the wrong place and its header loses its `}`.
const lifetime_source = "pub fn (b &'a Box[T]) get['a]() &'a T {
	assert b.value == b.value
	return &b.value
}

pub fn last() int {
	return 1
}
"

fn test_method_with_lifetimes_ends_at_its_brace() {
	end := source_balanced_declaration_end(lifetime_source, 0, `{`, `}`) or {
		assert false, 'no end found'
		return
	}
	assert lifetime_source[..end].ends_with('return &b.value\n}')
}

fn test_method_with_lifetimes_followed_by_another() {
	source := lifetime_source + "\npub fn (p &'a Plain) other['a]() &'a int {\n\treturn &p.value\n}\n"
	end := source_balanced_declaration_end(source, 0, `{`, `}`) or {
		assert false, 'no end found'
		return
	}
	assert source[..end] == lifetime_source.all_before('\n\npub fn last')
}

fn test_strings_still_hide_braces() {
	source := "fn f() string {\n\treturn '}a' + 'b{'\n}\n"
	end := source_balanced_declaration_end(source, 0, `{`, `}`) or {
		assert false, 'no end found'
		return
	}
	assert end == source.len - 1
}
