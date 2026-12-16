// Unit tests for the pieces of the module that do not need a full exchange.
module scram

import encoding.hex

fn test_mechanism_names() {
	assert Mechanism.sha1.name() == 'SCRAM-SHA-1'
	assert Mechanism.sha256.name() == 'SCRAM-SHA-256'
	assert Mechanism.sha512.name() == 'SCRAM-SHA-512'
	assert Mechanism.sha256.name_plus() == 'SCRAM-SHA-256-PLUS'
	assert Mechanism.sha1.size() == 20
	assert Mechanism.sha256.size() == 32
	assert Mechanism.sha512.size() == 64
}

fn test_mechanism_from_name_accepts_both_spellings() {
	assert mechanism_from_name('SCRAM-SHA-1')! == .sha1
	assert mechanism_from_name('SCRAM-SHA-256')! == .sha256
	assert mechanism_from_name('SCRAM-SHA-512')! == .sha512
	assert mechanism_from_name('SCRAM-SHA-256-PLUS')! == .sha256
	assert mechanism_from_name('SCRAM-SHA-512-PLUS')! == .sha512
}

fn test_mechanism_from_name_rejects_the_rest() {
	for name in ['', 'PLAIN', 'CRAM-MD5', 'scram-sha-256', 'SCRAM-SHA-224'] {
		mechanism_from_name(name) or {
			assert err.msg() == 'scram: unsupported mechanism: ${name}'
			assert err is UnsupportedMechanism, name
			continue
		}
		assert false, 'accepted the unsupported mechanism `${name}`'
	}
}

fn test_new_credentials_generates_a_fresh_salt() {
	first := new_credentials(.sha256, 'pencil')!
	second := new_credentials(.sha256, 'pencil')!
	assert first.salt.len == default_salt_size
	assert first.iterations == default_iterations
	assert first.stored_key.len == 32
	assert first.server_key.len == 32
	// The same password must not produce the same record twice, otherwise
	// a stolen database would show which users share a password.
	assert first.salt != second.salt
	assert first.stored_key != second.stored_key
}

fn test_derive_credentials_rejects_unusable_parameters() {
	derive_credentials(.sha256, 'pencil', []u8{}, 4096) or {
		assert err.msg() == 'scram: the salt must not be empty'
		derive_credentials(.sha256, 'pencil', 'salt'.bytes(), 0) or {
			assert err.msg() == 'scram: the iteration count must be at least 1, got 0'
			return
		}
		assert false, 'accepted a zero iteration count'
	}
	assert false, 'accepted an empty salt'
}

fn test_derive_credentials_rejects_an_iteration_count_above_the_wire_limit() {
	derive_credentials(.sha256, 'pencil', 'salt'.bytes(), max_wire_iterations + 1) or {
		assert err.msg().contains('must not exceed ${max_wire_iterations}')
		return
	}
	assert false, 'derived credentials with an iteration count outside the wire grammar'
}

// dummy_secret is a fixed secret for the `dummy_credentials` tests.
const dummy_secret = []u8{len: 32, init: u8(index)}

fn test_dummy_credentials_match_independent_vectors() {
	// HMAC(secret, label || 0x00 || 'nobody'), computed with Python's hmac
	// module, so that a change of labels, which changes every stable salt,
	// cannot go unnoticed.
	vectors := {
		Mechanism.sha1: ['a32361470cb638e400f278a96aa786b9', 'afff10634d650455fb19e96f31d7a88dd4803b54',
			'bb31e856046224b4163aaafaded0632a62a2dc7f']
		.sha256:        ['398b8e4668149b86f7b295382a22a5da',
			'aa357cb20a6ac10327435f6714b3aa5b3aa891d2d1ee7e1ab336a4a0997ecc2a',
			'e19cbd917c81c69860bfc3fae0a0bf78389338afcd643832cb9a547e8b2c990f']
		.sha512:        ['5e21e3caafb81fade3eb7331028891f0',
			'7dbd0523a0d52d34b33adb2fb6525efae358f9d39616ade8c68a060d78776c4e8b437551a4dba0ea38357bb48a631a64452af866f668a5adcefbf40b354f3021',
			'2c230ba72441790481467a522f5775801cf033c87615c55a31da5a23642d06fa940d4db75d68cf08d92520ce66183f67a80d00d2313610e114046f04c8d14924']
	}
	for mechanism, expected in vectors {
		creds := dummy_credentials(mechanism, dummy_secret, 'nobody', 4096)!
		assert creds.mechanism == mechanism
		assert creds.iterations == 4096
		assert creds.salt.len == default_salt_size
		assert creds.stored_key.len == mechanism.size()
		assert creds.server_key.len == mechanism.size()
		assert hex.encode(creds.salt) == expected[0], mechanism.name()
		assert hex.encode(creds.stored_key) == expected[1], mechanism.name()
		assert hex.encode(creds.server_key) == expected[2], mechanism.name()
	}
}

fn test_dummy_credentials_are_stable_per_name_and_unrelated_across_names() {
	first := dummy_credentials(.sha256, dummy_secret, 'nobody', 4096)!
	again := dummy_credentials(.sha256, dummy_secret, 'nobody', 4096)!
	assert first.salt == again.salt
	assert first.stored_key == again.stored_key
	// The salt depends on the name, not on the iteration count.
	assert dummy_credentials(.sha256, dummy_secret, 'nobody', 8192)!.salt == first.salt
	assert dummy_credentials(.sha256, dummy_secret, 'somebody', 4096)!.salt != first.salt
	assert dummy_credentials(.sha256, dummy_secret, 'Nobody', 4096)!.salt != first.salt
	other_secret := []u8{len: 32, init: u8(index + 1)}
	assert dummy_credentials(.sha256, other_secret, 'nobody', 4096)!.salt != first.salt
}

fn test_dummy_credentials_reject_unusable_parameters() {
	dummy_credentials(.sha256, []u8{len: 31}, 'nobody', 4096) or {
		assert err.msg() == 'scram: the secret must be at least 32 bytes long, got 31'
		dummy_credentials(.sha256, dummy_secret, '', 4096) or {
			assert err.msg() == 'scram: the user name must not be empty'
			dummy_credentials(.sha256, dummy_secret, 'nobody', 0) or {
				assert err.msg() == 'scram: the iteration count must be at least 1, got 0'
				dummy_credentials(.sha256, dummy_secret, 'nobody', max_wire_iterations + 1) or {
					assert err.msg().contains('must not exceed ${max_wire_iterations}')
					return
				}
				assert false, 'accepted an iteration count outside the wire grammar'
			}
			assert false, 'accepted a zero iteration count'
		}
		assert false, 'accepted an empty user name'
	}
	assert false, 'accepted a short secret'
}

fn test_verify_accepts_the_password_and_nothing_else() {
	for mechanism in [Mechanism.sha1, .sha256, .sha512] {
		creds := derive_credentials(mechanism, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
		assert creds.verify('pencil'), mechanism.name()
		assert !creds.verify('crayon'), mechanism.name()
		assert !creds.verify(''), mechanism.name()
		assert !creds.verify('pencil '), mechanism.name()
	}
}

fn test_verify_refuses_records_it_cannot_derive_or_that_do_not_match() {
	creds := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	assert !Credentials{
		...creds
		salt: []u8{}
	}.verify('pencil')
	assert !Credentials{
		...creds
		iterations: 0
	}.verify('pencil')
	// Keys derived with another hash, or cut short, never match.
	assert !Credentials{
		...creds
		mechanism: .sha512
	}.verify('pencil')
	assert !Credentials{
		...creds
		stored_key: creds.stored_key[..16]
	}.verify('pencil')
	assert !dummy_credentials(.sha256, dummy_secret, 'nobody', 4096)!.verify('pencil')
}

fn test_generated_nonces_are_unique_and_printable() {
	mut seen := map[string]bool{}
	for _ in 0 .. 256 {
		nonce := generate_nonce()!
		assert !seen[nonce], 'the CSPRNG repeated a nonce'
		seen[nonce] = true
		validate_nonce(nonce)!
	}
}

fn test_xor_is_its_own_inverse() {
	a := hex.decode('00112233445566778899aabbccddeeff')!
	b := hex.decode('ffeeddccbbaa99887766554433221100')!
	assert xor(xor(a, b), b) == a
	assert xor(a, a) == []u8{len: a.len}
}

fn test_credentials_survive_a_storage_round_trip() {
	for mechanism in [Mechanism.sha1, .sha256, .sha512] {
		original := derive_credentials(mechanism, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
		restored := parse_credentials(original.encode())!
		assert restored.mechanism == original.mechanism, mechanism.name()
		assert restored.salt == original.salt, mechanism.name()
		assert restored.iterations == original.iterations, mechanism.name()
		assert restored.stored_key == original.stored_key, mechanism.name()
		assert restored.server_key == original.server_key, mechanism.name()
	}
}

fn test_encode_matches_the_rfc_5803_layout() {
	credentials := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!
	encoded := credentials.encode()
	// mechanism $ iterations : salt $ stored : server
	assert encoded.starts_with('SCRAM-SHA-256\$4096:c2FsdHNhbHRzYWx0c2FsdA==\$')
	assert encoded.split('\$').len == 3
	assert encoded.split('\$')[2].split(':').len == 2
}

fn test_parse_credentials_refuses_a_broken_record() {
	good := derive_credentials(.sha256, 'pencil', 'saltsaltsaltsalt'.bytes(), 4096)!.encode()
	parts := good.split('\$')
	cases := {
		'empty':                      ''
		'no separators':              'SCRAM-SHA-256'
		'one separator':              '${parts[0]}\$${parts[1]}'
		'an unknown mechanism':       'SCRAM-MD5\$${parts[1]}\$${parts[2]}'
		'a -PLUS mechanism':          'SCRAM-SHA-256-PLUS\$${parts[1]}\$${parts[2]}'
		'no colon in the info':       '${parts[0]}\$4096\$${parts[2]}'
		'no colon in the value':      '${parts[0]}\$${parts[1]}\$abcd'
		'a zero iteration count':     '${parts[0]}\$0:c2FsdA==\$${parts[2]}'
		'a salt that is not base64':  '${parts[0]}\$4096:not!base64\$${parts[2]}'
		'an empty salt':              '${parts[0]}\$4096:\$${parts[2]}'
		'keys of the wrong length':   '${parts[0]}\$${parts[1]}\$c2hvcnQ=:c2hvcnQ='
		'keys for another mechanism': 'SCRAM-SHA-512\$${parts[1]}\$${parts[2]}'
	}
	for what, record in cases {
		parse_credentials(record) or {
			assert err is MalformedMessage || err is UnsupportedMechanism, '${what}: ${err}'
			continue
		}
		assert false, 'accepted a record with ${what}'
	}
}

fn test_secrets_are_not_rendered_by_str() {
	// V formats structs automatically, so anything printed while debugging must
	// not carry the password or the key material.
	client := new_client(username: 'alice', password: 'sup3r-s3cret')!
	assert !client.str().contains('sup3r-s3cret')
	assert client.str().contains('alice')

	credentials := derive_credentials(.sha256, 'sup3r-s3cret', 'saltsalt'.bytes(), 4096)!
	rendered := '${credentials}'
	assert !rendered.contains(credentials.server_key.hex())
	assert !rendered.contains(credentials.stored_key.hex())
	assert !rendered.contains('${credentials.server_key}')
	assert rendered.contains('SCRAM-SHA-256')

	mut server := new_server(
		lookup: fn [credentials] (username string) !Credentials {
			return credentials
		}
	)!
	server.first(client_first_of('alice'))!
	assert !server.str().contains('${credentials.server_key}')
	assert server.str().contains('alice')
}

fn client_first_of(username string) string {
	mut client := new_client(username: username, password: 'sup3r-s3cret') or { panic(err) }
	return client.first() or { panic(err) }
}

// Client checks for invalid server responses.

// The RFC 7677 §3 exchange, reused as a starting point that is known good, so
// that each test can change exactly one thing and watch the client react.
const rfc_nonce = 'rOprNGfwEbeRWgbNEkqO'
const rfc_server_first = 'r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
const rfc_server_final = 'v=6rriTRBi23WpRR/wtup+mMhUZUn/dB5nLTJRsjl95G4='

fn rfc_client() &Client {
	return new_client(username: 'user', password: 'pencil', nonce: rfc_nonce) or { panic(err) }
}

fn test_new_client_rejects_an_empty_username() {
	new_client(username: '', password: 'pencil') or {
		assert err.msg() == 'scram: the username must not be empty'
		return
	}
	assert false, 'accepted an empty username'
}

fn test_new_client_rejects_nul_bytes_in_sasl_names() {
	new_client(username: 'nul\0name', password: 'pencil') or {
		assert err.msg().contains('must not contain a NUL byte')
		new_client(username: 'user', password: 'pencil', authzid: 'nul\0authzid') or {
			assert err.msg().contains('must not contain a NUL byte')
			return
		}
		assert false, 'accepted a NUL byte in the authorization identity'
	}
	assert false, 'accepted a NUL byte in the username'
}

fn test_new_client_rejects_an_unusable_nonce() {
	// An empty `nonce` is the documented request for a generated one, so the
	// unusable values are the ones that would break the message grammar.
	for bad in ['a,b', 'with space', 'nul\0byte', 'trailing\n'] {
		new_client(username: 'user', password: 'pencil', nonce: bad) or { continue }
		assert false, 'accepted the nonce `${bad}`'
	}
}

fn test_new_client_rejects_channel_binding_without_a_name() {
	new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .required
			data: [u8(1), 2, 3]
		}
	) or {
		assert err.msg().contains('channel binding name is required')
		return
	}
	assert false, 'accepted channel binding without a type name'
}

fn test_an_empty_password_is_allowed() {
	// SCRAM has no opinion on password length, and a server may well store
	// credentials for one. Refusing it here would be this module inventing a
	// policy that belongs to the application.
	mut client := new_client(username: 'user', password: '', nonce: rfc_nonce)!
	assert client.first()! == 'n,,n=user,r=${rfc_nonce}'
	assert client.final(rfc_server_first)!.contains(',p=')
}

fn test_mechanism_name_follows_the_channel_binding() {
	plain := new_client(username: 'user', password: 'pencil')!
	assert plain.mechanism_name() == 'SCRAM-SHA-256'
	sha1_client := new_client(username: 'user', password: 'pencil', mechanism: .sha1)!
	assert sha1_client.mechanism_name() == 'SCRAM-SHA-1'
	bound := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .required
			name: 'tls-server-end-point'
			data: [u8(1), 2, 3]
		}
	)!
	assert bound.mechanism_name() == 'SCRAM-SHA-256-PLUS'
}

fn test_the_gs2_flag_reflects_the_channel_binding_mode() {
	mut unsupported := new_client(username: 'user', password: 'pencil', nonce: rfc_nonce)!
	assert unsupported.first()!.starts_with('n,,')

	mut downgraded := new_client(
		username:        'user'
		password:        'pencil'
		nonce:           rfc_nonce
		channel_binding: ChannelBinding{
			mode: .unsupported_by_server
		}
	)!
	assert downgraded.first()!.starts_with('y,,')

	mut bound := new_client(
		username:        'user'
		password:        'pencil'
		nonce:           rfc_nonce
		channel_binding: ChannelBinding{
			mode: .required
			name: 'tls-server-end-point'
			data: [u8(1), 2, 3]
		}
	)!
	assert bound.first()!.starts_with('p=tls-server-end-point,,')
}

fn test_the_authzid_is_escaped_in_the_gs2_header() {
	mut client := new_client(
		username: 'user'
		password: 'pencil'
		authzid:  'a,b=c'
		nonce:    rfc_nonce
	)!
	assert client.first()!.starts_with('n,a=a=2Cb=3Dc,')
}

fn test_the_username_is_escaped_in_the_first_message() {
	mut client := new_client(username: 'a,b=c', password: 'pencil', nonce: rfc_nonce)!
	assert client.first()! == 'n,,n=a=2Cb=3Dc,r=${rfc_nonce}'
}

fn test_the_steps_must_be_called_in_order() {
	mut client := rfc_client()
	client.final(rfc_server_first) or {
		assert err.msg().contains('final() must be called once, after first()')
		client.verify(rfc_server_final) or {
			assert err.msg().contains('verify() must be called once, after final()')
			client.first()!
			client.first() or {
				assert err.msg().contains('first() must be called exactly once')
				return
			}
			assert false, 'first() ran twice'
		}
		assert false, 'verify() ran before final()'
	}
	assert false, 'final() ran before first()'
}

fn test_a_server_nonce_that_does_not_extend_the_client_nonce_is_refused() {
	cases := {
		'a different nonce entirely': 'r=somethingelse,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
		'the client nonce unchanged': 'r=${rfc_nonce},s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
		'a prefix of it':             'r=${rfc_nonce[..4]},s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
	}
	for what, server_first in cases {
		mut client := rfc_client()
		client.first()!
		client.final(server_first) or {
			assert err is AuthenticationFailed, what
			continue
		}
		assert false, 'accepted ${what}'
	}
}

fn test_a_low_iteration_count_is_refused() {
	for count in [1, 100, 4095] {
		mut client := rfc_client()
		client.first()!
		client.final('r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=${count}') or {
			assert err.msg().contains('below the configured minimum of 4096')
			assert err is AuthenticationFailed
			continue
		}
		assert false, 'accepted ${count} iterations'
	}
}

fn test_the_iteration_floor_can_be_lowered_deliberately() {
	// Some deployments predate RFC 7677 §4 and still use 1000. Talking to them
	// has to be possible, but only by saying so explicitly.
	mut client := new_client(
		username:       'user'
		password:       'pencil'
		nonce:          rfc_nonce
		min_iterations: 1000
	)!
	client.first()!
	assert client.final('r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=1000')!.contains(',p=')
}

fn test_a_malformed_server_first_message_is_refused() {
	cases := {
		'empty':                          ''
		'no attributes':                  'garbage'
		'attribute with no value':        'r=,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
		'wrong attribute order':          's=W22ZaJ0SNY7soEsUEjb6gQ==,r=${rfc_nonce}srv,i=4096'
		'missing iteration count':        'r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ=='
		'salt is not base64':             'r=${rfc_nonce}srv,s=not!base64,i=4096'
		'salt is empty':                  'r=${rfc_nonce}srv,s=,i=4096'
		'iterations are not a number':    'r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=lots'
		'iterations are negative':        'r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=-1'
		'iterations have a leading zero': 'r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=04096'
		'a numeric attribute name':       'r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,1=4096'
	}
	for what, server_first in cases {
		mut client := rfc_client()
		client.first()!
		client.final(server_first) or {
			assert err is MalformedMessage, '${what}: ${err}'
			continue
		}
		assert false, 'accepted a server-first-message with ${what}'
	}
}

fn test_a_mandatory_extension_from_the_server_ends_the_exchange() {
	mut client := rfc_client()
	client.first()!
	client.final('m=somefeature,r=${rfc_nonce}srv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096') or {
		assert err.msg().contains('unsupported mandatory extension `somefeature`')
		assert err is MalformedMessage
		return
	}
	assert false, 'ignored a mandatory extension'
}

fn test_a_wrong_server_signature_is_refused() {
	mut client := rfc_client()
	client.first()!
	client.final(rfc_server_first)!
	client.verify('v=AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=') or {
		assert err.msg().contains('server signature does not match')
		assert err is AuthenticationFailed
		assert !client.done()
		return
	}
	assert false, 'accepted a forged server signature'
}

fn test_a_server_signature_of_the_wrong_length_is_refused() {
	mut client := rfc_client()
	client.first()!
	client.final(rfc_server_first)!
	client.verify('v=AAAA') or {
		assert err is AuthenticationFailed
		return
	}
	assert false, 'accepted a truncated server signature'
}

fn test_a_wrong_password_is_only_caught_by_the_server_signature() {
	// The client cannot know the password is wrong before the server answers:
	// this is what makes the last step mandatory rather than decorative.
	mut client := new_client(username: 'user', password: 'wrong', nonce: rfc_nonce)!
	client.first()!
	proof := client.final(rfc_server_first)!
	assert proof.contains(',p=')
	client.verify(rfc_server_final) or {
		assert err is AuthenticationFailed
		return
	}
	assert false, 'a wrong password produced a valid exchange'
}

fn test_a_server_refusal_surfaces_as_a_server_error() {
	mut client := rfc_client()
	client.first()!
	client.final(rfc_server_first)!
	client.verify('e=invalid-proof') or {
		if err is ServerError {
			assert err.code == 'invalid-proof'
		}
		assert err.msg() == 'scram: server refused the exchange: invalid-proof'
		assert err is ServerError
		return
	}
	assert false, 'a server refusal was treated as a success'
}

fn test_extension_server_refusals_accept_the_full_value_alphabet() {
	for code in ['rate_limit', 'has=equals', 'has space', 'café'] {
		mut client := rfc_client()
		client.first()!
		client.final(rfc_server_first)!
		client.verify('e=${code}') or {
			assert err is ServerError, code
			if err is ServerError {
				assert err.code == code
			}
			continue
		}
		assert false, 'a server refusal was treated as a success'
	}
}

fn test_a_server_final_message_cannot_contain_a_verifier_and_an_error() {
	for server_final in ['${rfc_server_final},e=invalid-proof', 'e=invalid-proof,${rfc_server_final}'] {
		mut client := rfc_client()
		client.first()!
		client.final(rfc_server_first)!
		client.verify(server_final) or {
			assert err is MalformedMessage, server_final
			assert err.msg().contains('must not contain both `v=` and `e=`'), server_final
			assert !client.done()
			continue
		}
		assert false, 'accepted conflicting server-final attributes `${server_final}`'
	}
}

fn test_a_malformed_server_final_message_is_refused() {
	for server_final in ['', 'garbage', 'x=something', 'v=not!base64', 'v='] {
		mut client := rfc_client()
		client.first()!
		client.final(rfc_server_first)!
		client.verify(server_final) or {
			assert err is MalformedMessage, server_final
			continue
		}
		assert false, 'accepted the server-final-message `${server_final}`'
	}
}

fn test_a_refused_exchange_is_not_reported_as_done() {
	mut client := rfc_client()
	client.first()!
	client.final(rfc_server_first)!
	client.verify('e=invalid-proof') or {
		// The exchange ended, but it ended badly: a caller that only looks at
		// `done()` must not conclude it authenticated.
		assert !client.done()
		// And the step cannot be retried against the same nonce.
		client.verify(rfc_server_final) or {
			assert err.msg().contains('verify() must be called once')
			return
		}
		assert false, 'verify() ran a second time after a refusal'
	}
	assert false, 'a server refusal was treated as a success'
}

fn test_a_failed_step_cannot_be_retried() {
	mut client := rfc_client()
	client.first()!
	client.final('r=nope,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096') or {
		client.final(rfc_server_first) or {
			assert err.msg().contains('final() must be called once')
			assert !client.done()
			return
		}
		assert false, 'final() ran again after a failure'
	}
	assert false, 'accepted a bad server nonce'
}
