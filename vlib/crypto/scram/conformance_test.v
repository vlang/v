// Conformance vectors for the SCRAM exchange.
//
// The first two are the normative examples of RFC 5802 §5 (SCRAM-SHA-1) and
// RFC 7677 §3 (SCRAM-SHA-256), reproduced verbatim from the RFC text. The
// others cover what the RFCs leave without an example: SHA-512, a user name
// needing `saslname` escaping, an authorization identity, channel binding,
// and a non-ASCII password.
//
// Every vector was produced by an independent implementation written straight
// from RFC 5802 §3, and every one of them — the two normative ones included —
// was then replayed through `github.com/xdg-go/scram` v1.2.0, the library the
// MongoDB Go driver authenticates with, which agrees on all four messages.
module scram

import encoding.base64
import encoding.hex

// server_nonce_of returns the part of a vector's combined nonce that the
// server contributed, so a `Server` can be pinned to reproduce the vector.
fn server_nonce_of(v Vector) string {
	nonce := v.server_first.all_after('r=').all_before(',')
	return nonce[v.client_nonce.len..]
}

// client_for builds a Client pinned to a vector's nonce and channel binding.
fn client_for(v Vector) !&Client {
	mut binding := ChannelBinding{}
	if v.cbind_name != '' {
		binding = ChannelBinding{
			mode: .required
			name: v.cbind_name
			data: v.cbind_data
		}
	}
	return new_client(
		username:        v.username
		password:        v.password
		mechanism:       v.mechanism
		authzid:         v.authzid
		channel_binding: binding
		nonce:           v.client_nonce
	)
}

fn (v Vector) salt() []u8 {
	return base64.decode(v.server_first.all_after(',s=').all_before(',i='))
}

fn test_client_reproduces_the_reference_messages() {
	for v in conformance_vectors {
		mut client := client_for(v)!
		assert client.first()! == v.client_first, v.name
		assert client.final(v.server_first)! == v.client_final, v.name
		client.verify(v.server_final) or { assert false, '${v.name}: ${err}' }
		assert client.done(), v.name
	}
}

fn test_server_reproduces_the_reference_messages() {
	for v in conformance_vectors {
		creds := Credentials{
			mechanism:  v.mechanism
			salt:       v.salt()
			iterations: v.iterations
			stored_key: hex.decode(v.stored_hex)!
			server_key: hex.decode(v.server_hex)!
		}
		mut binding := ChannelBinding{}
		if v.cbind_name != '' {
			binding = ChannelBinding{
				mode: .required
				name: v.cbind_name
				data: v.cbind_data
			}
		}
		mut server := new_server(
			mechanism:        v.mechanism
			channel_binding:  binding
			nonce:            server_nonce_of(v)
			// The vectors' UTF-8 user names are already in their SASLprep form.
			prepare_username: fn (username string) !string {
				return username
			}
			lookup:           fn [creds] (username string) !Credentials {
				return creds
			}
		)!
		assert server.first(v.client_first)! == v.server_first, v.name
		assert server.final(v.client_final)! == v.server_final, v.name
		assert server.done(), v.name
		assert server.username() == v.username, v.name
		assert server.authzid() == v.authzid, v.name
	}
}

fn test_derive_credentials_matches_the_reference_keys() {
	for v in conformance_vectors {
		creds := derive_credentials(v.mechanism, v.password, v.salt(), v.iterations)!
		assert creds.stored_key.hex() == v.stored_hex, v.name
		assert creds.server_key.hex() == v.server_hex, v.name
		assert creds.iterations == v.iterations, v.name
		assert creds.mechanism == v.mechanism, v.name
	}
}

fn test_hi_matches_the_reference_salted_passwords() {
	for v in conformance_vectors {
		salted := v.mechanism.hi(v.password.bytes(), v.salt(), v.iterations)
		assert salted.hex() == v.salted_hex, v.name
		assert salted.len == v.mechanism.size(), v.name
	}
}

// assert_hi_matches_naive_loop checks Hi() against the RFC 5802 §2.2 loop over
// one-shot HMAC. Reuse the reference state at each successive iteration count.
fn assert_hi_matches_naive_loop(m Mechanism, password []u8, salt []u8) {
	mut block := salt.clone()
	block << [u8(0), 0, 0, 1]
	mut u := m.hmac(password, block)
	mut result := u.clone()
	mut completed := 1
	for iterations in [1, 2, 1000, 4096] {
		for _ in completed .. iterations {
			u = m.hmac(password, u)
			for i in 0 .. result.len {
				result[i] ^= u[i]
			}
		}
		assert m.hi(password, salt, iterations) == result, '${m.name()} password.len=${password.len} iterations=${iterations}'
		completed = iterations
	}
}

fn test_hi_agrees_with_a_naive_hmac_loop() {
	salt := hex.decode('4142434445464748')!
	for m in [Mechanism.sha1, .sha256, .sha512] {
		// passwords shorter and longer than the HMAC block size
		for password in ['pencil'.bytes(), []u8{len: 200, init: u8(index)}] {
			assert_hi_matches_naive_loop(m, password, salt)
		}
	}
}

struct Vector {
	name         string
	mechanism    Mechanism
	username     string
	password     string
	authzid      string
	cbind_name   string
	cbind_data   []u8
	client_nonce string
	iterations   int
	client_first string
	server_first string
	client_final string
	server_final string
	salted_hex   string
	stored_hex   string
	server_hex   string
}

const conformance_vectors = [
	Vector{
		name:         'rfc5802_sha1'
		mechanism:    .sha1
		username:     'user'
		password:     'pencil'
		authzid:      ''
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'fyko+d2lbbFgONRv9qkxdawL'
		iterations:   4096
		client_first: 'n,,n=user,r=fyko+d2lbbFgONRv9qkxdawL'
		server_first: 'r=fyko+d2lbbFgONRv9qkxdawL3rfcNHYJY1ZVvWVs7j,s=QSXCR+Q6sek8bf92,i=4096'
		client_final: 'c=biws,r=fyko+d2lbbFgONRv9qkxdawL3rfcNHYJY1ZVvWVs7j,p=v0X8v3Bz2T0CJGbJQyF0X+HI4Ts='
		server_final: 'v=rmF9pqV8S7suAoZWja4dJRkFsKQ='
		salted_hex:   '1d96ee3a529b5a5f9e47c01f229a2cb8a6e15f7d'
		stored_hex:   'e9d94660c39d65c38fbad91c358f14da0eef2bd6'
		server_hex:   '0fe09258b3ac852ba502cc62ba903eaacdbf7d31'
	},
	Vector{
		name:         'rfc7677_sha256'
		mechanism:    .sha256
		username:     'user'
		password:     'pencil'
		authzid:      ''
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'rOprNGfwEbeRWgbNEkqO'
		iterations:   4096
		client_first: 'n,,n=user,r=rOprNGfwEbeRWgbNEkqO'
		server_first: 'r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
		client_final: 'c=biws,r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,p=dHzbZapWIk4jUhN+Ute9ytag9zjfMHgsqmmiz7AndVQ='
		server_final: 'v=6rriTRBi23WpRR/wtup+mMhUZUn/dB5nLTJRsjl95G4='
		salted_hex:   'c4a49510323ab4f952cac1fa99441939e78ea74d6be81ddf7096e87513dc615d'
		stored_hex:   '586e5df283e6dceb5c3e791d8b8528ec191e664045ce971792e2e6b5bb13e2a6'
		server_hex:   'c1f3cbc1c13a9d35a14c0990eed97629ea225863e566a4314ab99f3f00e5d9d5'
	},
	Vector{
		name:         'sha512'
		mechanism:    .sha512
		username:     'user'
		password:     'pencil'
		authzid:      ''
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'rOprNGfwEbeRWgbNEkqO'
		iterations:   4096
		client_first: 'n,,n=user,r=rOprNGfwEbeRWgbNEkqO'
		server_first: 'r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
		client_final: 'c=biws,r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,p=gMGXRcevScNtxZ6/8lQYpGtnsNAc3mGcmNomv+xnoOMw+3R2xNJdMNnzMlTN8PPC6wdp6dybEmDYXYTxwnYPJQ=='
		server_final: 'v=ZQnYEgWQMFmmsM8aQMF0nDDCy/AgCzkwk8CmMZYcMg0vSVlKDanekLtifDSeVGT4+5ZxXnJq199RVG2rR7N7Zw=='
		salted_hex:   'f16efe1be67f1d09502ebd5ed9262fddffba5a377ab4f0b687e5ed5ba0f50686b8a4ae166476da8ab3b951d2fa9238b63998f45461bc33a464814949cec9631d'
		stored_hex:   'e8002e6f7d3ae446119b216933644dc2a2be7869eb918b8459b5e7d7d2ec12606aceef106825cd735170a675fd3611f684affad1dce3f43a0ee43bd590e1dbbe'
		server_hex:   '8d91db6230b5687874fe129bc7206e1858c3ae08e02934f57ac03b6b05a229c459d28ff46f5c9611e6c179256490215ec1ff759cb0df285db89af0f99e613aac'
	},
	Vector{
		name:         'escaped_username'
		mechanism:    .sha256
		username:     'a,b=c'
		password:     'pencil'
		authzid:      ''
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'clientnoncevalue'
		iterations:   4096
		client_first: 'n,,n=a=2Cb=3Dc,r=clientnoncevalue'
		server_first: 'r=clientnoncevalueservernoncevalue,s=c2FsdHNhbHRzYWx0,i=4096'
		client_final: 'c=biws,r=clientnoncevalueservernoncevalue,p=mAxDUCU7uqrX8ugJFx0YeyeR6SpsPh8NwIg3VVhYOPI='
		server_final: 'v=bs9NAJ5oBl5qTt4nBsh+jI8HTkH4f00eDZnDbuCO/NA='
		salted_hex:   '1ae0aa4d817a79c294fe005e1c565d2240d9a26eb79e762d67a5ed080c0c446a'
		stored_hex:   '5f256a1f2488e060b439c6441c60acee66179c113baf08b221600a03cb121bd2'
		server_hex:   '73f468f717e0f4d36ee0a62acd79f87e30a604745e1e24525cdb54d5b8c3445b'
	},
	Vector{
		name:         'authzid'
		mechanism:    .sha256
		username:     'user'
		password:     'pencil'
		authzid:      'admin'
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'clientnoncevalue'
		iterations:   4096
		client_first: 'n,a=admin,n=user,r=clientnoncevalue'
		server_first: 'r=clientnoncevalueservernoncevalue,s=c2FsdHNhbHRzYWx0,i=4096'
		client_final: 'c=bixhPWFkbWluLA==,r=clientnoncevalueservernoncevalue,p=3FfNqGToGB71FEKlZCL+JtZgjEJvYdT9R5sKBAO3AfM='
		server_final: 'v=1RSa3Iu5z5Iet9kidUeNJmAKeOdyBzwQMIXtAfuvWtU='
		salted_hex:   '1ae0aa4d817a79c294fe005e1c565d2240d9a26eb79e762d67a5ed080c0c446a'
		stored_hex:   '5f256a1f2488e060b439c6441c60acee66179c113baf08b221600a03cb121bd2'
		server_hex:   '73f468f717e0f4d36ee0a62acd79f87e30a604745e1e24525cdb54d5b8c3445b'
	},
	Vector{
		name:         'channel_binding'
		mechanism:    .sha256
		username:     'user'
		password:     'pencil'
		authzid:      ''
		cbind_name:   'tls-server-end-point'
		cbind_data:   [u8(0x00), 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0a, 0x0b,
			0x0c, 0x0d, 0x0e, 0x0f, 0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18, 0x19,
			0x1a, 0x1b, 0x1c, 0x1d, 0x1e, 0x1f]
		client_nonce: 'clientnoncevalue'
		iterations:   4096
		client_first: 'p=tls-server-end-point,,n=user,r=clientnoncevalue'
		server_first: 'r=clientnoncevalueservernoncevalue,s=c2FsdHNhbHRzYWx0,i=4096'
		client_final: 'c=cD10bHMtc2VydmVyLWVuZC1wb2ludCwsAAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8=,r=clientnoncevalueservernoncevalue,p=Bl9ZPqOc0PRnfQbcsxDBdHFvs/irfY5cAY9///2hXEw='
		server_final: 'v=ctaZtb0RgoPWp5lsaMAammetaiK6ZitqSzKlJMWRv6U='
		salted_hex:   '1ae0aa4d817a79c294fe005e1c565d2240d9a26eb79e762d67a5ed080c0c446a'
		stored_hex:   '5f256a1f2488e060b439c6441c60acee66179c113baf08b221600a03cb121bd2'
		server_hex:   '73f468f717e0f4d36ee0a62acd79f87e30a604745e1e24525cdb54d5b8c3445b'
	},
	Vector{
		name:         'utf8_password'
		mechanism:    .sha256
		username:     'rené'
		password:     'pässwörd'
		authzid:      ''
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'clientnoncevalue'
		iterations:   10000
		client_first: 'n,,n=rené,r=clientnoncevalue'
		server_first: 'r=clientnoncevalueservernoncevalue,s=c2FsdHNhbHRzYWx0,i=10000'
		client_final: 'c=biws,r=clientnoncevalueservernoncevalue,p=NrtHNv7awL5KZ/rOvK46mzfMvAxvk4UiNkTBxGaEK1I='
		server_final: 'v=faJh6FpEnTwYd397AElAHqIB5g5AwZIFNA5uT6Fv2Vo='
		salted_hex:   'd6c4b3c07b85efc838b771f7fbdc0456d41226b2d13e9c7577199a3571d272fb'
		stored_hex:   '59c2e0b1992277a63efacab663766bc8476fb36389eda40c8ee65ed1c470794a'
		server_hex:   '90a296069bfd8fb1d08394eab964701a562c316ae8343c122524628d30518b0d'
	},
	Vector{
		name:         'min_iterations'
		mechanism:    .sha1
		username:     'user'
		password:     'pencil'
		authzid:      ''
		cbind_name:   ''
		cbind_data:   []u8{}
		client_nonce: 'clientnoncevalue'
		iterations:   4096
		client_first: 'n,,n=user,r=clientnoncevalue'
		server_first: 'r=clientnoncevalueservernoncevalue,s=c2FsdHNhbHRzYWx0,i=4096'
		client_final: 'c=biws,r=clientnoncevalueservernoncevalue,p=gAEjRo87i97AqQag7Xa7LkE/Ohc='
		server_final: 'v=7jImVhD+ep8a6fy+p1OzhHs4ND0='
		salted_hex:   '0885e928b73f79ce2d1e05ef72d6a3148c3b66e8'
		stored_hex:   'c46c6e5e4034522126ce29b6f1b3427d5e0998bf'
		server_hex:   '591299d40b67907afa1d913afffa25e01c5b13b6'
	},
]

// Server behaviour: the checks that stand between a server and a client that
// guesses, replays or rewrites parts of the exchange.

const pencil_salt = 'saltsaltsaltsalt'.bytes()
const pencil_sha256_credentials = derive_credentials(.sha256, 'pencil', pencil_salt, 4096) or {
	panic(err)
}

// pencil_credentials is the record a server would have stored for `user`.
fn pencil_credentials(mechanism Mechanism) Credentials {
	if mechanism == .sha256 {
		return pencil_sha256_credentials
	}
	return derive_credentials(mechanism, 'pencil', pencil_salt, 4096) or { panic(err) }
}

// server_for builds a server that knows exactly one user.
fn server_for(mechanism Mechanism, binding ChannelBinding) &Server {
	creds := pencil_credentials(mechanism)
	return new_server(
		mechanism:       mechanism
		channel_binding: binding
		lookup:          fn [creds] (username string) !Credentials {
			return creds
		}
	) or { panic(err) }
}

// run_exchange drives both halves and returns the two clients' view of it.
fn run_exchange(mut client Client, mut server Server) ! {
	server_first := server.first(client.first()!)!
	server_final := server.final(client.final(server_first)!)!
	client.verify(server_final)!
}

fn test_a_full_exchange_succeeds_for_every_mechanism() {
	for mechanism in [Mechanism.sha1, .sha256, .sha512] {
		mut server := server_for(mechanism, ChannelBinding{})
		mut client := new_client(username: 'user', password: 'pencil', mechanism: mechanism)!
		run_exchange(mut client, mut server) or { assert false, '${mechanism.name()}: ${err}' }
		assert client.done(), mechanism.name()
		assert server.done(), mechanism.name()
		assert server.username() == 'user', mechanism.name()
	}
}

fn test_a_full_exchange_succeeds_with_a_randomly_salted_record() {
	creds := new_credentials(.sha256, 'pencil')!
	mut server := new_server(
		lookup: fn [creds] (username string) !Credentials {
			return creds
		}
	)!
	mut client := new_client(username: 'user', password: 'pencil')!
	run_exchange(mut client, mut server)!
	assert client.done() && server.done()
}

fn test_a_full_exchange_succeeds_with_channel_binding() {
	binding := ChannelBinding{
		mode: .required
		name: 'tls-server-end-point'
		data: 'a hash of the server certificate'.bytes()
	}
	mut server := server_for(.sha256, binding)
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: binding
	)!
	run_exchange(mut client, mut server)!
	assert client.mechanism_name() == 'SCRAM-SHA-256-PLUS'
	assert server.mechanism_name() == 'SCRAM-SHA-256-PLUS'
}

fn test_a_full_exchange_carries_the_authorization_identity() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'pencil', authzid: 'admin,role=x')!
	run_exchange(mut client, mut server)!
	assert server.authzid() == 'admin,role=x'
	assert server.username() == 'user'
}

fn test_the_server_prepares_the_authorization_identity_before_exposing_it() {
	creds := pencil_credentials(.sha256)
	mut server := new_server(
		nonce:           'servernonce'
		prepare_authzid: fn (authzid string) !string {
			return authzid.replace('\u00ad', '')
		}
		lookup:          fn [creds] (username string) !Credentials {
			return creds
		}
	)!
	server.first('n,a=admin\u00adrole,n=user,r=clientnonce')!
	assert server.authzid() == 'adminrole'
}

fn test_the_server_rejects_unprepared_non_ascii_authorization_identities_by_default() {
	creds := pencil_credentials(.sha256)
	mut server := new_server(
		nonce:  'servernonce'
		lookup: fn [creds] (username string) !Credentials {
			return creds
		}
	)!
	server.first('n,a=admin\u00adrole,n=user,r=clientnonce') or {
		assert err is MalformedMessage
		assert err.msg().contains('ServerConfig.prepare_authzid')
		return
	}
	assert false, 'accepted an unprepared non-ASCII authorization identity'
}

fn test_a_full_exchange_carries_an_escaped_user_name() {
	creds := pencil_credentials(.sha256)
	mut server := new_server(
		lookup: fn [creds] (username string) !Credentials {
			assert username == 'a,b=c'
			return creds
		}
	)!
	mut client := new_client(username: 'a,b=c', password: 'pencil')!
	run_exchange(mut client, mut server)!
	assert server.username() == 'a,b=c'
}

fn test_the_server_prepares_the_username_before_lookup() {
	creds := pencil_credentials(.sha256)
	mut server := new_server(
		nonce:            'servernonce'
		prepare_username: fn (username string) !string {
			return username.replace('\u00ad', '')
		}
		lookup:           fn [creds] (username string) !Credentials {
			assert username == 'IX'
			return creds
		}
	)!
	server.first('n,,n=I\u00adX,r=clientnonce')!
	assert server.username() == 'IX'
}

fn test_the_server_rejects_unprepared_non_ascii_usernames_by_default() {
	creds := pencil_credentials(.sha256)
	mut server := new_server(
		nonce:  'servernonce'
		lookup: fn [creds] (username string) !Credentials {
			return creds
		}
	)!
	server.first('n,,n=I\u00adX,r=clientnonce') or {
		assert err is MalformedMessage
		assert err.msg().contains('ServerConfig.prepare_username with SASLprep')
		return
	}
	assert false, 'accepted an unprepared non-ASCII username'
}

fn test_a_wrong_password_is_refused() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'crayon')!
	run_exchange(mut client, mut server) or {
		assert err.msg().contains('client proof does not match')
		assert err is AuthenticationFailed
		assert !server.done()
		return
	}
	assert false, 'a wrong password was accepted'
}

fn test_dummy_credentials_fail_like_a_wrong_password() {
	secret := []u8{len: 32, init: u8(index)}
	mut server := new_server(
		nonce:  'servernonce'
		lookup: fn [secret] (username string) !Credentials {
			return dummy_credentials(.sha256, secret, username, 4096)
		}
	)!
	mut client := new_client(username: 'nobody', password: 'pencil', nonce: 'clientnonce')!
	run_exchange(mut client, mut server) or {
		assert err.msg().contains('client proof does not match')
		assert err is AuthenticationFailed
		assert !server.done()
		return
	}
	assert false, 'an exchange against dummy credentials succeeded'
}

// LookupResult is what an application's `lookup` callback remembers about one
// exchange.
struct LookupResult {
mut:
	unknown bool
}

// authenticate runs an exchange the way an application should around `Server`:
// it refuses a name its lookup marked unknown before it sends the
// server-final-message or accepts the user. The lookup hands out credentials
// that do verify, so that only the application's own record can refuse.
fn authenticate(known bool) !string {
	creds := pencil_credentials(.sha256)
	mut result := &LookupResult{}
	mut server := new_server(
		nonce:  'servernonce'
		lookup: fn [creds, known, mut result] (username string) !Credentials {
			result.unknown = !known
			return creds
		}
	)!
	mut client := new_client(username: 'user', password: 'pencil', nonce: 'clientnonce')!
	server_final := server.final(client.final(server.first(client.first()!)!)!)!
	if result.unknown {
		return error('unknown user')
	}
	client.verify(server_final)!
	return server.username()
}

fn test_the_application_refuses_an_unknown_name_whatever_the_proof() {
	assert authenticate(true)! == 'user'
	authenticate(false) or {
		assert err.msg() == 'unknown user'
		return
	}
	assert false, 'an unknown name was accepted'
}

fn test_an_unknown_user_aborts_the_exchange() {
	mut server := new_server(
		lookup: fn (username string) !Credentials {
			return error('no such user: ${username}')
		}
	)!
	mut client := new_client(username: 'ghost', password: 'pencil')!
	server.first(client.first()!) or {
		assert err.msg() == 'no such user: ghost'
		return
	}
	assert false, 'an unknown user was let through'
}

fn test_credentials_for_another_mechanism_are_refused() {
	creds := pencil_credentials(.sha1)
	mut server := new_server(
		mechanism: .sha256
		lookup:    fn [creds] (username string) !Credentials {
			return creds
		}
	)!
	mut client := new_client(username: 'user', password: 'pencil')!
	server.first(client.first()!) or {
		assert err.msg().contains('are for SCRAM-SHA-1, but this server speaks SCRAM-SHA-256')
		return
	}
	assert false, 'mismatched credentials were used'
}

fn test_incomplete_credentials_are_refused() {
	for creds in [
		Credentials{
			mechanism:  .sha256
			salt:       []u8{}
			iterations: 4096
		},
		Credentials{
			mechanism:  .sha256
			salt:       'salt'.bytes()
			iterations: 0
		},
	] {
		mut server := new_server(
			lookup: fn [creds] (username string) !Credentials {
				return creds
			}
		)!
		mut client := new_client(username: 'user', password: 'pencil')!
		server.first(client.first()!) or {
			assert err.msg().contains('incomplete')
			continue
		}
		assert false, 'incomplete credentials were used'
	}
}

fn test_stored_iteration_count_must_fit_the_wire_grammar() {
	base := pencil_credentials(.sha256)
	creds := Credentials{
		...base
		iterations: max_wire_iterations + 1
	}
	mut server := new_server(
		lookup: fn [creds] (username string) !Credentials {
			return creds
		}
	)!
	mut client := new_client(username: 'user', password: 'pencil')!
	server.first(client.first()!) or {
		assert err.msg().contains('above the SCRAM wire maximum of ${max_wire_iterations}')
		return
	}
	assert false, 'sent an iteration count that the SCRAM grammar cannot represent'
}

fn test_the_steps_must_be_called_in_order() {
	mut server := server_for(.sha256, ChannelBinding{})
	server.final('c=biws,r=x,p=y') or {
		assert err.msg().contains('final() must be called once, after first()')
		mut client := new_client(username: 'user', password: 'pencil')!
		first := client.first()!
		server.first(first)!
		server.first(first) or {
			assert err.msg().contains('first() must be called exactly once')
			return
		}
		assert false, 'first() ran twice'
	}
	assert false, 'final() ran before first()'
}

fn test_a_malformed_client_first_message_is_refused() {
	cases := {
		'empty':                    ''
		'no GS2 header':            'n=user'
		'an incomplete GS2 header': 'n,n=user,r=abc'
		'an unknown GS2 flag':      'z,,n=user,r=abc'
		'a bad authzid marker':     'n,zz,n=user,r=abc'
		'a missing user name':      'n,,r=abc'
		'an empty user name':       'n,,n=,r=abc'
		'a missing nonce':          'n,,n=user'
		'a bad escape in the name': 'n,,n=a=FFb,r=abc'
		'a mandatory extension':    'n,,m=feature,n=user,r=abc'
		'a nonce with a space':     'n,,n=user,r=a b'
	}
	for what, client_first in cases {
		mut server := server_for(.sha256, ChannelBinding{})
		server.first(client_first) or {
			assert err is MalformedMessage, '${what}: ${err}'
			continue
		}
		assert false, 'accepted a client-first-message with ${what}'
	}
}

fn test_a_malformed_client_final_message_is_refused() {
	cases := {
		'empty':                      ''
		'a missing channel binding':  'r=NONCE,p=AAAA'
		'a missing proof':            'c=biws,r=NONCE'
		'the proof not last':         'c=biws,p=AAAA,r=NONCE'
		'a proof that is not base64': 'c=biws,r=NONCE,p=not!base64'
	}
	for what, template in cases {
		mut server := server_for(.sha256, ChannelBinding{})
		mut client := new_client(username: 'user', password: 'pencil')!
		server_first := server.first(client.first()!)!
		nonce := server_first.all_after('r=').all_before(',')
		server.final(template.replace('NONCE', nonce)) or {
			assert err is MalformedMessage, '${what}: ${err}'
			continue
		}
		assert false, 'accepted a client-final-message with ${what}'
	}
}

fn test_a_proof_of_the_wrong_length_is_refused() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'pencil')!
	server_first := server.first(client.first()!)!
	nonce := server_first.all_after('r=').all_before(',')
	server.final('c=biws,r=${nonce},p=${base64.encode([u8(1), 2, 3])}') or {
		assert err.msg().contains('is 3 bytes, expected 32')
		assert err is AuthenticationFailed
		return
	}
	assert false, 'accepted a short proof'
}

fn test_a_replayed_nonce_from_another_exchange_is_refused() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'pencil')!
	server.first(client.first()!)!
	// A client-final-message that is internally consistent, but built on the
	// nonce of a different exchange.
	mut other_server := server_for(.sha256, ChannelBinding{})
	mut other_client := new_client(username: 'user', password: 'pencil')!
	other_first := other_server.first(other_client.first()!)!
	stolen := other_client.final(other_first)!
	server.final(stolen) or {
		assert err.msg().contains('nonce does not match')
		assert err is AuthenticationFailed
		return
	}
	assert false, 'a message from another exchange was accepted'
}

fn test_a_rewritten_channel_binding_is_refused() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'pencil')!
	server_first := server.first(client.first()!)!
	final := client.final(server_first)!
	// `biws` is base64 of `n,,`; swap it for the base64 of a header claiming an
	// authorization identity the client never asked for.
	forged := final.replace('c=biws,', 'c=${base64.encode('n,a=root,'.bytes())},')
	server.final(forged) or {
		assert err.msg().contains('channel binding data does not match')
		assert err is AuthenticationFailed
		return
	}
	assert false, 'a rewritten GS2 header was accepted'
}

fn test_a_stripped_channel_binding_is_detected_as_a_downgrade() {
	// The server offers -PLUS, so a client that claims it did not is either
	// broken or being downgraded by something in the middle.
	binding := ChannelBinding{
		mode: .required
		name: 'tls-server-end-point'
		data: 'binding data'.bytes()
	}
	mut server := server_for(.sha256, binding)
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .unsupported_by_server
		}
	)!
	server.first(client.first()!) or {
		assert err.msg().contains('requires the `tls-server-end-point` channel binding')
		assert err is AuthenticationFailed
		return
	}
	assert false, 'a downgraded exchange was accepted'
}

fn test_a_channel_binding_the_server_does_not_offer_is_refused() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .required
			name: 'tls-exporter'
			data: 'binding data'.bytes()
		}
	)!
	server.first(client.first()!) or {
		assert err.msg().contains('`tls-exporter` channel binding, which this server does not offer')
		assert err is MalformedMessage
		return
	}
	assert false, 'accepted a channel binding the server does not offer'
}

fn test_a_different_binding_type_is_refused() {
	mut server := server_for(.sha256, ChannelBinding{
		mode: .required
		name: 'tls-server-end-point'
		data: 'binding data'.bytes()
	})
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .required
			name: 'tls-exporter'
			data: 'binding data'.bytes()
		}
	)!
	server.first(client.first()!) or {
		assert err is AuthenticationFailed
		return
	}
	assert false, 'accepted a mismatched channel binding type'
}

fn test_different_binding_data_is_refused() {
	// Same type on both sides, different data: this is the case channel
	// binding exists for, a proxy terminating TLS in the middle.
	mut server := server_for(.sha256, ChannelBinding{
		mode: .required
		name: 'tls-server-end-point'
		data: 'the real certificate'.bytes()
	})
	mut client := new_client(
		username:        'user'
		password:        'pencil'
		channel_binding: ChannelBinding{
			mode: .required
			name: 'tls-server-end-point'
			data: 'the proxy certificate'.bytes()
		}
	)!
	server_first := server.first(client.first()!)!
	server.final(client.final(server_first)!) or {
		assert err.msg().contains('channel binding data does not match')
		assert err is AuthenticationFailed
		return
	}
	assert false, 'accepted an exchange bound to a different channel'
}

fn test_server_error_message_renders_a_refusal() {
	assert server_error_message('invalid-proof') == 'e=invalid-proof'
	assert server_error_message('unknown-user') == 'e=unknown-user'
	for code in ['AZaz09.-_', 'has=equals', 'has space', 'café'] {
		assert server_error_message(code) == 'e=${code}', code
	}
	// A code that would break the grammar is replaced rather than emitted.
	for code in ['', 'has,comma', 'control\0byte'] {
		assert server_error_message(code) == 'e=other-error', code
	}
	assert server_error_message([u8(0xff)].bytestr()) == 'e=other-error'
}

fn test_a_refusal_travels_to_the_client() {
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'crayon')!
	server_first := server.first(client.first()!)!
	final := client.final(server_first)!
	refusal := server.final(final) or { server_error_message('invalid-proof') }
	client.verify(refusal) or {
		assert err is ServerError
		return
	}
	assert false, 'the client did not see the refusal'
}

fn test_a_rejected_client_cannot_try_another_proof() {
	// One Server value is one exchange. Letting a rejected client send a second
	// proof would turn a fixed nonce into an offline guessing oracle.
	mut server := server_for(.sha256, ChannelBinding{})
	mut client := new_client(username: 'user', password: 'crayon')!
	server_first := server.first(client.first()!)!
	server.final(client.final(server_first)!) or {
		assert !server.done()
		mut honest := new_client(username: 'user', password: 'pencil', nonce: 'x')!
		honest.first()!
		second_try := honest.final(server_first) or { '' }
		server.final(second_try) or {
			assert err.msg().contains('final() must be called once')
			return
		}
		assert false, 'the server accepted a second proof'
	}
	assert false, 'a wrong password was accepted'
}
