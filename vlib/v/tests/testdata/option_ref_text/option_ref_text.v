module option_ref_text

@[heap]
pub struct Text {
	value string
}

// str returns the text stored at this reference.
pub fn (text &Text) str() string {
	return text.value
}

// lookup returns the fixture text when the name matches.
pub fn lookup(name string) ?&Text {
	if name != 'Truncate' {
		return none
	}
	return &Text{
		value: '<div class="Truncate">abc</div>'
	}
}
