fn test_is_title_ignores_repeated_spaces() {
	assert 'Hello  World'.is_title()
	assert ' Hello World '.is_title()
	assert 'hello  world'.title().is_title()
	assert !'Hello  world'.is_title()
	assert !''.is_title()
	assert !'   '.is_title()
}
