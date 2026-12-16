// Unit tests for the message grammar helpers of RFC 5802 §7.
module scram

fn test_escape_saslname_escapes_only_what_the_grammar_forbids() {
	assert escape_saslname('user')! == 'user'
	assert escape_saslname('')! == ''
	assert escape_saslname('a,b')! == 'a=2Cb'
	assert escape_saslname('a=b')! == 'a=3Db'
	assert escape_saslname('a,b=c')! == 'a=2Cb=3Dc'
	assert escape_saslname(',')! == '=2C'
	assert escape_saslname('=')! == '=3D'
	// An equals sign must be escaped before a comma, otherwise the `=` of the
	// `=2C` produced for the comma would be escaped in turn.
	assert escape_saslname('=,')! == '=3D=2C'
	assert escape_saslname('=2C')! == '=3D2C'
	// Non-ASCII passes through: the grammar is defined over UTF-8 octets.
	assert escape_saslname('rené')! == 'rené'
}

fn test_escape_saslname_refuses_a_nul_byte() {
	escape_saslname('nul\0name') or {
		assert err.msg().contains('must not contain a NUL byte')
		return
	}
	assert false, 'accepted a NUL byte in a SASL name'
}

fn test_escape_saslname_refuses_invalid_utf8() {
	name := [u8(0xff)].bytestr()
	escape_saslname(name) or {
		assert err.msg().contains('must contain valid UTF-8')
		return
	}
	assert false, 'accepted invalid UTF-8 in a SASL name'
}

fn test_unescape_saslname_reverses_escape_saslname() {
	for name in ['user', '', 'a,b', 'a=b', 'a,b=c', ',', '=', '=,', '=2C', 'rené', '=3D=2C=3D'] {
		assert unescape_saslname(escape_saslname(name)!)! == name, name
	}
}

fn test_unescape_saslname_refuses_anything_it_did_not_produce() {
	cases := {
		'an unknown escape':           'a=FFb'
		'a lowercase escape':          'a=2cb'
		'a truncated escape':          'ab='
		'a nearly truncated one':      'ab=2'
		'a raw comma':                 'a,b'
		'a raw comma after an escape': '=2C,'
		'a NUL byte':                  'nul\0name'
	}
	for what, name in cases {
		unescape_saslname(name) or {
			assert err is MalformedMessage, what
			continue
		}
		assert false, 'accepted ${what}: `${name}`'
	}
}

fn test_parse_attributes_splits_a_well_formed_message() {
	attrs := parse_attributes('r=abc,s=c2FsdA==,i=4096')!
	assert attrs.len == 3
	assert attrs[0].key == `r` && attrs[0].value == 'abc'
	assert attrs[1].key == `s` && attrs[1].value == 'c2FsdA=='
	assert attrs[2].key == `i` && attrs[2].value == '4096'
}

fn test_parse_attributes_keeps_equals_signs_inside_values() {
	// Base64 padding lives in the value, so only the first `=` separates.
	attrs := parse_attributes('p=dGVzdA==')!
	assert attrs.len == 1
	assert attrs[0].value == 'dGVzdA=='
}

fn test_parse_attributes_keeps_equals_signs_in_extension_values() {
	// RFC 5802 §7 defines value-char as value-safe-char or `=`, and uses
	// that value production for extension attributes.
	attrs := parse_attributes('x=a=b')!
	assert attrs.len == 1
	assert attrs[0].key == `x` && attrs[0].value == 'a=b'
}

fn test_parse_attributes_refuses_an_empty_extension_value() {
	parse_attributes('x=') or {
		assert err is MalformedMessage
		return
	}
	assert false, 'accepted an empty extension value'
}

fn test_parse_attributes_accepts_a_utf8_extension_value() {
	attrs := parse_attributes('x=rené')!
	assert attrs.len == 1
	assert attrs[0].key == `x` && attrs[0].value == 'rené'
}

fn test_parse_attributes_refuses_a_nul_byte_in_any_value() {
	for message in ['x=\0', 'r=nonce,x=before\0after'] {
		parse_attributes(message) or {
			assert err is MalformedMessage, message
			assert err.msg().contains('must not contain a NUL byte'), message
			continue
		}
		assert false, 'accepted a NUL byte in `${message}`'
	}
}

fn test_parse_attributes_refuses_invalid_utf8_in_any_value() {
	message := [u8(`x`), `=`, 0xff].bytestr()
	parse_attributes(message) or {
		assert err is MalformedMessage
		assert err.msg().contains('must contain valid UTF-8')
		return
	}
	assert false, 'accepted invalid UTF-8 in an attribute value'
}

fn test_parse_attributes_refuses_duplicate_names() {
	for message in ['r=one,r=two', 'r=one,s=c2FsdA==,r=two'] {
		parse_attributes(message) or {
			assert err is MalformedMessage, message
			assert err.msg().contains('duplicate `r=` attribute'), message
			continue
		}
		assert false, 'accepted duplicate attributes in `${message}`'
	}
}

fn test_parse_attributes_refuses_a_nonleading_mandatory_extension() {
	parse_attributes('r=nonce,m=feature') or {
		assert err is MalformedMessage
		assert err.msg().contains('mandatory extension attribute `m=` must be first')
		return
	}
	assert false, 'accepted a non-leading mandatory extension'
}

fn test_parse_attributes_refuses_malformed_input() {
	cases := {
		'an empty message':       ''
		'no equals sign':         'abc'
		'a long name':            'rr=abc'
		'a digit as a name':      '1=abc'
		'a punctuation name':     '-=abc'
		'an empty trailing part': 'r=abc,'
		'an empty leading part':  ',r=abc'
	}
	for what, message in cases {
		parse_attributes(message) or {
			assert err is MalformedMessage, what
			continue
		}
		assert false, 'accepted ${what}: `${message}`'
	}
}

fn test_parse_positive_int_follows_the_posit_number_rule() {
	assert parse_positive_int('1', 'n')! == 1
	assert parse_positive_int('4096', 'n')! == 4096
	assert parse_positive_int('999999999', 'n')! == 999999999
}

fn test_parse_positive_int_refuses_anything_lenient() {
	cases := {
		'empty':            ''
		'a leading zero':   '04096'
		'just zero':        '0'
		'a plus sign':      '+1'
		'a minus sign':     '-1'
		'a space':          ' 1'
		'a trailing space': '1 '
		'a float':          '1.5'
		'hexadecimal':      '0x10'
		'letters':          'lots'
		'too many digits':  '1234567890'
	}
	for what, value in cases {
		parse_positive_int(value, 'iteration count') or {
			assert err is MalformedMessage, what
			continue
		}
		assert false, 'accepted ${what}: `${value}`'
	}
}

fn test_decode_base64_refuses_non_canonical_encodings() {
	assert decode_base64('', 'x')! == []u8{}
	assert decode_base64('dGVzdA==', 'x')! == 'test'.bytes()
	for value in ['dGVzdA', 'dGVzdA=', 'dGVzdA===', 'not!base64', 'dGVz dA==', '====', '{AAA',
		'AAA{', '=AAA', 'AA=A'] {
		decode_base64(value, 'the salt') or {
			assert err.msg() == 'scram: malformed message: the salt is not valid base64'
			assert err is MalformedMessage, value
			continue
		}
		assert false, 'accepted the non-canonical base64 `${value}`'
	}
}

fn test_gs2_header_rendering() {
	none_binding := ChannelBinding{}
	assert none_binding.gs2_header('')! == 'n,,'
	assert none_binding.gs2_header('admin')! == 'n,a=admin,'
	assert none_binding.gs2_header('a,b')! == 'n,a=a=2Cb,'

	downgraded := ChannelBinding{
		mode: .unsupported_by_server
	}
	assert downgraded.gs2_header('')! == 'y,,'

	bound := ChannelBinding{
		mode: .required
		name: 'tls-server-end-point'
		data: [u8(1), 2, 3]
	}
	assert bound.gs2_header('')! == 'p=tls-server-end-point,,'
	assert bound.gs2_header('admin')! == 'p=tls-server-end-point,a=admin,'
}

fn test_gs2_header_refuses_an_unusable_binding_name() {
	for name in ['', 'has,comma', 'has=equals', 'has space', 'has_underscore', 'control\0byte',
		'café'] {
		binding := ChannelBinding{
			mode: .required
			name: name
			data: [u8(1)]
		}
		binding.gs2_header('') or { continue }
		assert false, 'accepted the channel binding name `${name}`'
	}
}

fn test_gs2_header_accepts_the_complete_binding_name_alphabet() {
	binding := ChannelBinding{
		mode: .required
		name: 'AZaz09.-'
		data: [u8(1)]
	}
	assert binding.gs2_header('')! == 'p=AZaz09.-,,'
}

fn test_cbind_input_appends_data_only_when_bound() {
	none_binding := ChannelBinding{}
	assert none_binding.cbind_input('n,,') == 'n,,'.bytes()

	// Data set but not bound: it must be ignored, not silently mixed in.
	unused := ChannelBinding{
		mode: .unsupported_by_server
		data: [u8(9), 9]
	}
	assert unused.cbind_input('y,,') == 'y,,'.bytes()

	bound := ChannelBinding{
		mode: .required
		name: 'tls-exporter'
		data: [u8(1), 2, 3]
	}
	mut expected := 'p=tls-exporter,,'.bytes()
	expected << [u8(1), 2, 3]
	assert bound.cbind_input('p=tls-exporter,,') == expected
}

fn test_split_gs2_header_separates_the_three_parts() {
	header, authzid, bare := split_gs2_header('n,,n=user,r=abc')!
	assert header == 'n,,'
	assert authzid == ''
	assert bare == 'n=user,r=abc'

	header2, authzid2, bare2 := split_gs2_header('y,a=admin,n=user,r=abc')!
	assert header2 == 'y,a=admin,'
	assert authzid2 == 'admin'
	assert bare2 == 'n=user,r=abc'

	header3, authzid3, bare3 := split_gs2_header('p=tls-exporter,a=a=2Cb,n=user,r=abc')!
	assert header3 == 'p=tls-exporter,a=a=2Cb,'
	assert authzid3 == 'a,b'
	assert bare3 == 'n=user,r=abc'
}

fn test_split_gs2_header_refuses_invalid_utf8_authzid() {
	client_first := [u8(`n`), `,`, `a`, `=`, 0xff, `,`, `n`, `=`, `u`, `s`, `e`, `r`, `,`, `r`,
		`=`, `a`, `b`, `c`].bytestr()
	split_gs2_header(client_first) or {
		assert err is MalformedMessage
		assert err.msg().contains('must contain valid UTF-8')
		return
	}
	assert false, 'accepted invalid UTF-8 in a GS2 authorization identity'
}

fn test_split_gs2_header_refuses_a_broken_header() {
	for message in ['', 'n', 'n,', 'nn=user,r=abc', 'n,zz,n=user'] {
		split_gs2_header(message) or {
			assert err is MalformedMessage, message
			continue
		}
		assert false, 'accepted the GS2 header of `${message}`'
	}
}

fn test_validate_nonce_matches_the_printable_rule() {
	// RFC 5802 §7: printable is 0x21-0x7E minus the comma.
	validate_nonce('!')!
	validate_nonce('~')!
	validate_nonce('rOprNGfwEbeRWgbNEkqO')!
	validate_nonce('%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0')!
	validate_nonce('a+b/c=')!
	for bad in ['', ' ', 'a,b', 'a b', 'tab\there', 'nul\0here', 'newline\n', 'é'] {
		validate_nonce(bad) or { continue }
		assert false, 'accepted the nonce `${bad}`'
	}
}

// What a hostile or misconfigured peer gets to choose. The conformance
// vectors check that two honest peers agree; these check that a peer which
// does not play along cannot obtain a protection it has not earned, and
// cannot make a configuration mistake look like a wrong password.

// bound_binding is a complete channel binding, as a caller with access to its
// TLS layer would build one.
fn bound_binding() ChannelBinding {
	return ChannelBinding{
		mode: .required
		name: 'tls-server-end-point'
		data: 'a hash of the server certificate'.bytes()
	}
}

// server_with builds a server that answers every user with `credentials`.
fn server_with(credentials Credentials) !&Server {
	return new_server(
		lookup: fn [credentials] (username string) !Credentials {
			return credentials
		}
	)
}

fn test_channel_binding_without_data_is_refused_rather_than_binding_nothing() {
	// `p=` announces a -PLUS mechanism, so an exchange that reaches the wire
	// without binding data leaves both peers believing the connection is tied
	// to their TLS channel when nothing ties it.
	starved := ChannelBinding{
		mode: .required
		name: 'tls-exporter'
	}
	new_client(username: 'user', password: 'pencil', channel_binding: starved) or {
		assert err.msg().contains('channel binding data is required')
		new_server(
			channel_binding: starved
			lookup:          fn (username string) !Credentials {
				return new_credentials(.sha256, 'pencil')!
			}
		) or {
			assert err.msg().contains('channel binding data is required')
			return
		}
		assert false, 'the server accepted a .required binding with no data'
	}
	assert false, 'the client accepted a .required binding with no data'
}

fn test_a_complete_channel_binding_still_works() {
	// The check above must not have made channel binding unusable.
	mut client :=
		new_client(username: 'user', password: 'pencil', channel_binding: bound_binding())!
	assert client.mechanism_name() == 'SCRAM-SHA-256-PLUS'
	assert client.first()!.starts_with('p=tls-server-end-point,,')
}

fn test_credentials_of_the_wrong_length_are_a_configuration_error() {
	// Truncated keys fail the proof check on their own, but as an
	// `AuthenticationFailed`, which reads as a user typing the wrong password.
	truncated := Credentials{
		mechanism:  .sha256
		salt:       'saltsaltsaltsalt'.bytes()
		iterations: 4096
		stored_key: [u8(1), 2, 3]
		server_key: [u8(4), 5, 6]
	}
	mut server := server_with(truncated)!
	mut client := new_client(username: 'user', password: 'pencil')!
	server.first(client.first()!) or {
		assert err !is AuthenticationFailed
		assert err.msg().contains('3 and 3 byte keys')
		assert err.msg().contains('needs 32')
		return
	}
	assert false, 'the server accepted credentials with 3 byte keys'
}

fn test_an_empty_authzid_in_the_gs2_header_is_malformed() {
	// `a=` with nothing after it is not an absent authzid: RFC 5802 §7 spells
	// authzid as `a=` saslname, and saslname is `1*`.
	mut server := server_with(new_credentials(.sha256, 'pencil')!)!
	server.first('n,a=,n=user,r=clientnonce') or {
		assert err is MalformedMessage
		assert err.msg().contains('authorization identity')
		return
	}
	assert false, 'the server accepted an empty `a=` authorization identity'
}

fn test_a_duplicate_attribute_in_the_client_first_message_is_malformed() {
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	mut server := server_with(credentials)!
	mut client := new_client(username: 'user', password: 'pencil')!
	client_first := client.first()!
	server.first('${client_first},r=injected') or {
		assert err is MalformedMessage
		assert err.msg().contains('duplicate `r=` attribute')
		return
	}
	assert false, 'the server accepted a duplicate `r=` attribute'
}

fn test_an_extension_injected_into_the_server_first_message_breaks_the_proof() {
	// Unknown extensions are ignored, as RFC 5802 §7 requires, but they are
	// still covered by the auth message, so rewriting one is detected.
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	mut server := server_with(credentials)!
	mut client := new_client(username: 'user', password: 'pencil')!
	server_first := server.first(client.first()!)!
	server.final(client.final('${server_first},x=injected')!) or {
		assert err is AuthenticationFailed
		return
	}
	assert false, 'an extension injected into the server-first-message went unnoticed'
}

fn test_a_proof_of_the_wrong_length_is_refused_before_it_is_used() {
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	mut server := server_with(credentials)!
	mut client := new_client(username: 'user', password: 'pencil')!
	server_first := server.first(client.first()!)!
	client_final := client.final(server_first)!
	without_proof := client_final.all_before(',p=')
	server.final('${without_proof},p=AAAA') or {
		assert err is AuthenticationFailed
		assert err.msg().contains('3 bytes, expected 32')
		return
	}
	assert false, 'the server accepted a 3 byte proof'
}

fn test_an_absurd_iteration_count_is_refused_without_doing_the_work() {
	// The grammar allows nine digits, and `hi()` would run every one of them
	// before the server has proved anything at all.
	mut client := new_client(username: 'user', password: 'pencil', nonce: 'clientnonce')!
	_ := client.first()!
	client.final('r=clientnonceserver,s=c2FsdHNhbHRzYWx0c2FsdA==,i=999999999') or {
		assert err is AuthenticationFailed
		assert err.msg().contains('above the configured maximum of ${default_max_iterations}')
		return
	}
	assert false, 'the client accepted 999999999 iterations'
}

fn test_the_iteration_count_ceiling_is_configurable() {
	mut strict := new_client(
		username:       'user'
		password:       'pencil'
		nonce:          'clientnonce'
		max_iterations: 8192
	)!
	_ := strict.first()!
	strict.final('r=clientnonceserver,s=c2FsdHNhbHRzYWx0c2FsdA==,i=32768') or {
		assert err is AuthenticationFailed
		assert err.msg().contains('above the configured maximum of 8192')
		return
	}
	assert false, 'the client accepted 32768 iterations against a ceiling of 8192'
}

fn test_a_ceiling_below_the_floor_is_refused_at_construction() {
	// 1024 is below the 4096 floor, so no count could ever be accepted: a
	// client configured that way would fail every exchange for a reason that
	// looks like the server's fault.
	new_client(username: 'user', password: 'pencil', max_iterations: 1024) or {
		assert err.msg().contains('must not be below min_iterations')
		return
	}
	assert false, 'accepted a ceiling below the floor'
}

fn test_an_iteration_floor_above_the_wire_maximum_is_refused_at_construction() {
	new_client(
		username:       'user'
		password:       'pencil'
		min_iterations: max_wire_iterations + 1
		max_iterations: max_wire_iterations + 1
	) or {
		assert err.msg().contains('must not exceed the SCRAM wire maximum of ${max_wire_iterations}')
		return
	}
	assert false, 'accepted an iteration floor above the SCRAM wire maximum'
}

fn test_a_count_between_the_floor_and_the_ceiling_is_still_accepted() {
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(),
		default_iterations)!
	mut server := server_with(credentials)!
	mut client := new_client(username: 'user', password: 'pencil')!
	server_final := server.final(client.final(server.first(client.first()!)!)!)!
	client.verify(server_final)!
	assert client.done() && server.done()
}

// plus_advertising_server offers both the base and the `-PLUS` mechanism, and
// this exchange runs the base one — the case where a stripped advertisement
// is invisible to the mode alone.
fn plus_advertising_server() !&Server {
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	return new_server(
		advertises_plus: true
		lookup:          fn [credentials] (username string) !Credentials {
			return credentials
		}
	)
}

fn test_a_y_flag_is_a_downgrade_when_the_server_advertises_plus() {
	// The client says it supports channel binding and saw no `-PLUS` in the
	// list. This server put one there, so something rewrote the list.
	mut server := plus_advertising_server()!
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .unsupported_by_server
		}
	)!
	server.first(client.first()!) or {
		assert err is AuthenticationFailed
		assert err.msg().contains('altered in transit')
		return
	}
	assert false, 'the server accepted a `y` flag while advertising a -PLUS mechanism'
}

fn test_an_n_flag_stays_valid_when_the_server_advertises_plus() {
	// A client that cannot do channel binding at all is not being downgraded,
	// so the same server must still authenticate it.
	mut server := plus_advertising_server()!
	mut client := new_client(username: 'user', password: 'pencil')!
	server_final := server.final(client.final(server.first(client.first()!)!)!)!
	client.verify(server_final)!
	assert client.done() && server.done()
}

fn test_a_y_flag_is_legitimate_when_the_server_advertises_no_plus() {
	// Unchanged behaviour for a server that really offers nothing better.
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	mut server := server_with(credentials)!
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .unsupported_by_server
		}
	)!
	server_final := server.final(client.final(server.first(client.first()!)!)!)!
	client.verify(server_final)!
	assert client.done() && server.done()
}

fn test_a_server_nonce_that_is_not_printable_is_refused() {
	// A valid prefix is not enough: the suffix is the server's to choose, and
	// the client echoes the whole thing back on the wire.
	suffixes := {
		'a space':          'has space'
		'a control byte':   'has\x01control'
		'a non-ASCII byte': 'hasé'
		'a delete byte':    'has\x7f'
	}
	for what, suffix in suffixes {
		mut client := new_client(username: 'user', password: 'pencil', nonce: 'clientnonce')!
		_ := client.first()!
		client.final('r=clientnonce${suffix},s=c2FsdHNhbHRzYWx0c2FsdA==,i=4096') or {
			assert err is MalformedMessage, what
			assert err.msg().contains('not a printable string'), what
			continue
		}
		assert false, 'the client accepted a server nonce with ${what}'
	}
}

fn test_a_printable_server_nonce_is_still_accepted() {
	// The `printable` range is 0x21-0x7E minus the comma, which is wider than
	// the base64 alphabet a generated nonce uses.
	mut client := new_client(username: 'user', password: 'pencil', nonce: 'clientnonce')!
	_ := client.first()!
	client_final := client.final('r=clientnonce~!@#\$%^&*()_+,s=c2FsdHNhbHRzYWx0c2FsdA==,i=4096')!
	assert client_final.contains('r=clientnonce~!@#\$%^&*()_+,')
}
