module xml

fn test_escape() {
	assert escape_text('Normal string') == 'Normal string'
	assert escape_text('12 < 34') == '12 &lt; 34'
	assert escape_text('12 > 34') == '12 &gt; 34'
	assert escape_text('12 & 34') == '12 &amp; 34'
	assert escape_text('He said, "Very well, let us proceed."') == 'He said, &quot;Very well, let us proceed.&quot;'
	assert escape_text("He said, 'Very well, let us proceed.'") == 'He said, &apos;Very well, let us proceed.&apos;'

	assert escape_text('Do not escape ©.') == 'Do not escape ©.'

	mut reverse_entities := default_entities_reverse.clone()
	reverse_entities['©'] = 'copy'
	assert escape_text('Do escape ©.', reverse_entities: reverse_entities) == 'Do escape &copy;.'
}

fn test_unescape() ! {
	assert unescape_text('Normal string')! == 'Normal string'
	assert unescape_text('12 &lt; 34')! == '12 < 34'
	assert unescape_text('12 &gt; 34')! == '12 > 34'
	assert unescape_text('12 &amp; 34')! == '12 & 34'
	assert unescape_text('He said, &quot;Very well, let us proceed.&quot;')! == 'He said, "Very well, let us proceed."'
	assert unescape_text('He said, &apos;Very well, let us proceed.&apos;')! == "He said, 'Very well, let us proceed.'"

	unescape_text('12 &invalid; 34') or { assert err.msg() == 'Unknown entity: invalid' }

	unescape_text('Do not unescape &copy;') or { assert err.msg() == 'Unknown entity: copy' }

	mut entities := default_entities.clone()
	entities['copy'] = '©'
	assert unescape_text('Do unescape &copy;.', entities: entities)! == 'Do unescape ©.'
}

fn test_unescape_numeric_references() {
	assert unescape_text('&#9;&#10;&#13;&#32;&#x41;&#128512;')! == '\t\n\r A😀'
	for reference in ['&#0;', '&#xD800;', '&#xFFFE;', '&#x110000;', '&#;', '&#x;', '&#-1;',
		'&#999999999999999999999;'] {
		if text := unescape_text(reference) {
			assert false, 'accepted ${reference}: ${text}'
		} else {
			assert err.msg().starts_with('Invalid XML character reference: ')
		}
	}
}
