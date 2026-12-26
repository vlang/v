module pg

import crypto.hmac
import crypto.md5
import crypto.pbkdf2
import crypto.rand
import crypto.sha256
import encoding.base64
import viltrum.http1

// Logging in runs once per connection: off the request path.

// login handles a backend message before the connection's first ReadyForQuery; it may
// append an answer to peer.wbuf. true once the server is ready for queries.
fn (mut peer Peer) login(mut cl Client, t u8, body []u8) !bool {
	if t == `E` {
		return error('postgres: ' + http1.pg_field(body, 0, body.len, `M`))
	}
	if t == `Z` {
		return true
	}
	if t != `R` || body.len < 4 {
		return false // ParameterStatus, BackendKeyData, notices
	}
	match http1.pg_be32(body, 0) {
		0 {}
		3 {
			at := pg_msg(mut peer.wbuf, `p`)
			pg_put_cstr(mut peer.wbuf, cl.spec.password)
			pg_seal(mut peer.wbuf, at)
		}
		5 {
			if body.len < 8 {
				return error('postgres: a short MD5 request')
			}
			inner := md5.hexhash(cl.spec.password + cl.spec.user)
			mut b := inner.bytes()
			b << body[4..8]
			at := pg_msg(mut peer.wbuf, `p`)
			pg_put_cstr(mut peer.wbuf, 'md5' + md5.sum(b).hex())
			pg_seal(mut peer.wbuf, at)
		}
		10 {
			if !body[4..].bytestr().contains('SCRAM-SHA-256') {
				return error('postgres: the server offers no SCRAM-SHA-256')
			}
			peer.bare = 'n=,r=' + base64.encode(rand.bytes(18)!)
			first := 'n,,' + peer.bare
			at := pg_msg(mut peer.wbuf, `p`)
			pg_put_cstr(mut peer.wbuf, 'SCRAM-SHA-256')
			pg_put32(mut peer.wbuf, first.len)
			http1.append_str(mut peer.wbuf, first)
			pg_seal(mut peer.wbuf, at)
		}
		11 {
			final := peer.scram_final(mut cl, body[4..].bytestr())!
			at := pg_msg(mut peer.wbuf, `p`)
			http1.append_str(mut peer.wbuf, final)
			pg_seal(mut peer.wbuf, at)
		}
		12 {
			server_key := hmac.new(peer.salted, 'Server Key'.bytes(), sha256.sum, sha256.block_size)
			want := 'v=' +
				base64.encode(hmac.new(server_key, peer.auth.bytes(), sha256.sum, sha256.block_size))
			if body[4..].bytestr().trim_space() != want {
				return error('postgres: the server did not prove it knows the password')
			}
		}
		else {
			return error('postgres: authentication method ${http1.pg_be32(body, 0)} is not supported')
		}
	}

	return false
}

// scram_final answers the server's first SCRAM message (RFC 5802, RFC 7677). The
// salted password costs `i` rounds of PBKDF2; a client derives it once per salt.
fn (mut peer Peer) scram_final(mut cl Client, server_first string) !string {
	mut snonce := ''
	mut salt := ''
	mut iter := 0
	for kv in server_first.split(',') {
		if kv.starts_with('r=') {
			snonce = kv[2..]
		} else if kv.starts_with('s=') {
			salt = kv[2..]
		} else if kv.starts_with('i=') {
			iter = kv[2..].int()
		}
	}
	if !peer.bare.contains(',r=') || !snonce.starts_with(peer.bare.all_after(',r=')) || iter < 1
		|| iter > 1_000_000 {
		return error('postgres: a bad SCRAM challenge')
	}
	key := salt + ',' + iter.str()
	if cl.salt_of != key {
		// shortcut: the password is not SASLprep-normalised, which only matters for non-ASCII ones
		cl.salted = pbkdf2.key(cl.spec.password.bytes(), base64.decode(salt), iter, 32,
			sha256.new())!
		cl.salt_of = key
	}
	peer.salted = cl.salted
	client_key := hmac.new(peer.salted, 'Client Key'.bytes(), sha256.sum, sha256.block_size)
	stored := sha256.sum(client_key)
	without_proof := 'c=biws,r=' + snonce
	peer.auth = peer.bare + ',' + server_first + ',' + without_proof
	mut proof := hmac.new(stored, peer.auth.bytes(), sha256.sum, sha256.block_size)
	for i in 0 .. proof.len {
		proof[i] ^= client_key[i]
	}
	return without_proof + ',p=' + base64.encode(proof)
}
