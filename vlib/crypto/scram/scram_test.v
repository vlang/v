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

// Unit tests for the message grammar helpers of RFC 5802 §7.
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
