module imap

fn test_single_numbers_collapse_into_ranges() {
	// The whole point of the set: four numbers go out as one range, because a
	// command line is not obliged to be long enough for the alternative.
	assert seq_set([u32(1), 2, 3, 4]).str() == '1:4'
	assert seq_set([u32(4), 3, 2, 1]).str() == '1:4'
	assert seq_set([u32(2), 84, 882]).str() == '2,84,882'
	assert seq_set([u32(1), 2, 3, 7, 8, 12]).str() == '1:3,7:8,12'
}

fn test_a_large_run_stays_short_on_the_wire() {
	mut all := []u32{}
	for i in u32(1) .. 50001 {
		all << i
	}
	set := seq_set(all)
	assert set.str() == '1:50000'
	assert set.len() == 1
}

fn test_duplicates_and_overlaps_fold_together() {
	assert seq_set([u32(5), 5, 5]).str() == '5'
	mut s := seq_range(1, 10)
	s.add_range(5, 20)
	assert s.str() == '1:20'
	s.add_range(21, 21)
	assert s.str() == '1:21'
	// A gap of one is not a gap.
	mut t := seq_range(1, 3)
	t.add_range(4, 6)
	assert t.str() == '1:6'
	// A gap of two is.
	mut u := seq_range(1, 3)
	u.add_range(5, 6)
	assert u.str() == '1:3,5:6'
}

fn test_the_star_stands_for_the_last_message() {
	assert seq_all().str() == '1:*'
	assert seq_range(5, seq_star).str() == '5:*'
	assert seq_range(seq_star, seq_star).str() == '*'
	// `*` is the largest value there is, so a range given the other way round
	// still ends at it.
	assert seq_range(seq_star, 5).str() == '5:*'
}

fn test_the_largest_number_is_not_the_star() {
	assert parse_seq_set('4294967295')!.str() == '4294967295'
	assert seq_set([u32(0xffffffff)]).str() == '4294967295'
}

fn test_an_open_range_swallows_what_follows_it() {
	mut s := seq_range(5, seq_star)
	s.add(9)
	s.add_range(100, 200)
	assert s.str() == '5:*'
	s.add(1)
	assert s.str() == '1,5:*'
}

fn test_ranges_are_ordered() {
	mut s := SeqSet{}
	s.add(100)
	s.add(3)
	s.add(50)
	assert s.str() == '3,50,100'
}

fn test_empty_set_renders_to_nothing() {
	s := SeqSet{}
	assert s.is_empty()
	assert s.str() == ''
	assert seq_set([]).is_empty()
}

fn test_parse_round_trip() {
	for text in ['1', '1:4', '2,84,882', '1:3,7:8,12', '5:*', '*', '1:*'] {
		assert parse_seq_set(text)!.str() == text, 'round trip failed for ${text}'
	}
	// A set written the long way comes back the short way, which is the same
	// set.
	assert parse_seq_set('1,2,3')!.str() == '1:3'
	assert parse_seq_set('4:2')!.str() == '2:4'
	assert parse_seq_set('')!.is_empty()
}

fn test_parse_rejects_what_is_not_a_set() {
	for bad in ['0', 'a', '1:', ':4', '1,,2', '4294967296', '1:2:3'] {
		parse_seq_set(bad) or { continue }
		assert false, '`${bad}` is not a sequence set but was accepted'
	}
}

fn test_contains() {
	s := parse_seq_set('1:3,7,10:*')!
	assert s.contains(1)
	assert s.contains(3)
	assert !s.contains(4)
	assert s.contains(7)
	assert !s.contains(8)
	assert s.contains(10)
	assert s.contains(999999)
}

fn test_numbers_expands_a_closed_set() {
	assert parse_seq_set('1:3,7')!.numbers()! == [u32(1), 2, 3, 7]
	// An open set has no end the client knows, so it cannot be expanded.
	parse_seq_set('5:*')!.numbers() or { return }
	assert false, 'expanding an open range must fail'
}

// The vectors below come from RFC 3501 section 5.1.3 and RFC 2152, plus the
// mailbox names real servers hand out. They were cross-checked against
// Python's `utf-7` codec with `/` swapped for `,`, which is the same encoding
// arrived at independently.
fn test_ascii_passes_through() {
	for s in ['INBOX', 'Sent', 'Work/Reports', 'a b c', '~/Mail', 'x!\$%*()[]{}#'] {
		assert utf7_encode(s) == s
		assert utf7_decode(s)! == s
	}
}

fn test_the_shift_character_stands_for_itself() {
	assert utf7_encode('A&B') == 'A&-B'
	assert utf7_decode('A&-B')! == 'A&B'
	assert utf7_encode('&') == '&-'
	assert utf7_decode('&-')! == '&'
	assert utf7_encode('&&') == '&-&-'
	assert utf7_decode('&-&-')! == '&&'
}

fn test_rfc_examples() {
	// The two names RFC 3501 prints, one Japanese and one mixed.
	assert utf7_decode('~peter/mail/&U,BTFw-/&ZeVnLIqe-')! == '~peter/mail/台北/日本語'
	assert utf7_encode('~peter/mail/台北/日本語') == '~peter/mail/&U,BTFw-/&ZeVnLIqe-'
	// RFC 2060's own example of the ampersand escape.
	assert utf7_decode('&-')! == '&'
}

fn test_round_trip() {
	names := [
		'Rapports 2026',
		'Éléments envoyés',
		'Корзина',
		'垃圾桶',
		'受信トレイ',
		'📨 Newsletters',
		'a&b',
		'&&&',
		'Travail/Clients/Société Générale',
		'√±≈',
		'\x01control',
		'ünïcödé/nëstèd/pàth',
	]
	for name in names {
		encoded := utf7_encode(name)
		// The encoded form is always plain printable ASCII, which is what lets
		// a mailbox name travel as a quoted string rather than a literal.
		for ch in encoded {
			assert ch >= 0x20 && ch <= 0x7e, 'encoding ${name} left a raw octet ${ch}'
		}
		assert utf7_decode(encoded)! == name, 'round trip failed for ${name}'
	}
}

fn test_astral_plane_uses_a_surrogate_pair() {
	// U+1F4E8 is above the basic plane, so it takes two UTF-16 units, which is
	// four octets and therefore a longer base64 run.
	encoded := utf7_encode('📨')
	assert encoded == '&2D3c6A-'
	assert utf7_decode(encoded)! == '📨'
}

fn test_one_run_covers_consecutive_non_ascii() {
	// Shifting out and straight back in for each character would be the
	// superfluous shift the RFC tells servers to reject.
	assert utf7_encode('日本語').count('&') == 1
	assert utf7_encode('日a本') == '&ZeU-a&Zyw-'
}

fn test_control_characters_are_encoded() {
	// A tab is below the self-representing range, so it may not be sent bare.
	assert utf7_encode('a\tb') == 'a&AAk-b'
	assert utf7_decode('a&AAk-b')! == 'a\tb'
}

fn test_malformed_input_is_rejected() {
	// A shift that never ends.
	assert fails(fn () ! {
		utf7_decode('&AOk')!
	})
	// A character outside the base64 alphabet.
	assert fails(fn () ! {
		utf7_decode('&A!k-')!
	})
	// `/` belongs to standard base64, not this one.
	assert fails(fn () ! {
		utf7_decode('&A/k-')!
	})
	// A run holding half a UTF-16 unit.
	assert fails(fn () ! {
		utf7_decode('&AAAA-')!
	})
	// A high surrogate with nothing after it.
	assert fails(fn () ! {
		utf7_decode('&2D0-')!
	})
	// A low surrogate on its own.
	assert fails(fn () ! {
		utf7_decode('&3Og-')!
	})
}

fn test_raw_utf8_is_tolerated_on_the_way_in() {
	// Some servers ignore the convention and send UTF-8 directly. Refusing it
	// would hide their mailboxes from a caller for no gain.
	assert utf7_decode('Éléments')! == 'Éléments'
}

// fails reports whether `f` returned an error, which keeps the negative cases
// above to one line each.
fn fails(f fn () !) bool {
	f() or { return true }
	return false
}
