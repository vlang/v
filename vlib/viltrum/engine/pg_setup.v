module engine

import crypto.hmac
import crypto.md5
import crypto.pbkdf2
import crypto.rand
import crypto.sha256
import encoding.base64
import net
import net.urllib
import sync
import time
import viltrum.http1

// Databases are declared and resolved at startup (App.postgres); logging in runs once
// per connection. Neither is on the request path: the client itself is pg.v.

// PgOptions tunes a database (App.postgres). Counts are per worker.
pub struct PgOptions {
pub:
	max_conns    int           = 4                // connections open to the database
	max_queue    int           = 1024             // queries waiting for room; past it they answer .busy
	max_pipeline int           = 32               // queries in flight on one connection
	timeout      time.Duration = 10 * time.second // from the query to its whole result
	max_result   int           = 1024 * 1024      // a query's result; past it the query answers .too_big
}

// HostAddr is where a database's connections go, shared by every worker. It starts at
// the address resolved at startup; a lost connection has the name resolved again, on a
// thread of its own (refresh), so a database that moves (a failover, a managed service's
// new address) is found by a later connection without the event loop waiting on DNS.
@[heap]
pub struct HostAddr {
mut:
	mu        sync.Mutex
	name      string // host:port, as the URL gave it
	addr      net.Addr
	resolving bool
	last      u64 // time.sys_mono_now() of the last resolve started
}

// get is the address a new connection dials.
fn (mut h HostAddr) get() net.Addr {
	h.mu.lock()
	a := h.addr
	h.mu.unlock()
	return a
}

// refresh resolves the name again on a new thread, unless one is at it or started less
// than a second ago: a database that is down fails every connection, and DNS should not
// hear about each one.
fn (mut h HostAddr) refresh() {
	if h.name == '' {
		return
	}
	now := time.sys_mono_now()
	h.mu.lock()
	start := !h.resolving && (h.last == 0 || now - h.last >= u64(time.second))
	if start {
		h.resolving = true
		h.last = now
	}
	h.mu.unlock()
	if start {
		spawn h.resolve() // cold: at most once a second
	}
}

fn (mut h HostAddr) resolve() {
	addrs := net.resolve_addrs(h.name, .unspec, .tcp) or { []net.Addr{} }
	h.mu.lock()
	if addrs.len > 0 {
		h.addr = addrs[0] // a name that does not resolve now keeps the address it had
	}
	h.resolving = false
	h.mu.unlock()
}

// PgSpec is a database resolved at startup (new_postgres, new_redis), and the
// statements every connection to a Postgres prepares (App.prepare).
pub struct PgSpec {
pub:
	addr     net.Addr // resolved at startup
	host     &HostAddr = &HostAddr{}
	user     string
	password string
	database string // Redis: the database number SELECT picks, '' for 0
	opts     PgOptions
	redis    bool
pub mut:
	stmts []string
}

// new_postgres resolves a `postgres://user:password@host[:port]/database` URL once,
// at startup: the event loop never waits on DNS.
pub fn new_postgres(url string, opts PgOptions) !PgSpec {
	if !url.starts_with('postgres://') && !url.starts_with('postgresql://') {
		return error('viltrum: a database URL starts with postgres:// (${url})')
	}
	u := urllib.parse(url)!
	who := u.user or { return error('viltrum: a database URL names its user (${url})') }
	if who.username == '' || u.hostname() == '' {
		return error('viltrum: a database URL is postgres://user:password@host[:port]/database')
	}
	if u.query().get('sslmode') or { 'disable' } !in ['disable', 'allow', 'prefer'] {
		return error('viltrum: TLS to the database is not supported yet (${url})')
	}
	port := if u.port() == '' { '5432' } else { u.port() }
	host := if u.hostname().contains(':') { '[${u.hostname()}]' } else { u.hostname() }
	addrs := net.resolve_addrs('${host}:${port}', .unspec, .tcp)!
	if addrs.len == 0 {
		return error('viltrum: ${u.hostname()} did not resolve')
	}
	if opts.max_conns < 1 || opts.max_queue < 0 || opts.max_pipeline < 1 || opts.max_result < 1 {
		return error('viltrum: database ${u.hostname()}: max_conns, max_pipeline and max_result must be positive')
	}
	db := u.path.trim_left('/')
	return PgSpec{
		addr:     addrs[0]
		host:     &HostAddr{
			name: '${host}:${port}'
			addr: addrs[0]
		}
		user:     who.username
		password: who.password
		database: if db == '' { who.username } else { db }
		opts:     opts
	}
}

// new_redis resolves a `redis://[[user]:password@]host[:port][/db]` URL once, at
// startup. Each connection sends AUTH and SELECT first, when the URL asks for them.
pub fn new_redis(url string, opts PgOptions) !PgSpec {
	if url.starts_with('rediss://') {
		return error('viltrum: TLS to Redis is not supported yet (${url})')
	}
	if !url.starts_with('redis://') {
		return error('viltrum: a Redis URL starts with redis:// (${url})')
	}
	u := urllib.parse(url)!
	if u.hostname() == '' {
		return error('viltrum: a Redis URL is redis://[[user]:password@]host[:port][/db]')
	}
	db := u.path.trim_left('/')
	if db != '' && (db.int() < 0 || db.int().str() != db) {
		return error('viltrum: the Redis database is a number (${url})')
	}
	port := if u.port() == '' { '6379' } else { u.port() }
	host := if u.hostname().contains(':') { '[${u.hostname()}]' } else { u.hostname() }
	addrs := net.resolve_addrs('${host}:${port}', .unspec, .tcp)!
	if addrs.len == 0 {
		return error('viltrum: ${u.hostname()} did not resolve')
	}
	if opts.max_conns < 1 || opts.max_queue < 0 || opts.max_pipeline < 1 || opts.max_result < 1 {
		return error('viltrum: Redis ${u.hostname()}: max_conns, max_pipeline and max_result must be positive')
	}
	mut user := ''
	mut password := ''
	if who := u.user {
		user = who.username
		password = who.password
	}
	return PgSpec{
		addr:     addrs[0]
		host:     &HostAddr{
			name: '${host}:${port}'
			addr: addrs[0]
		}
		user:     user
		password: password
		database: if db == '0' { '' } else { db }
		opts:     opts
		redis:    true
	}
}

// login handles a backend message before the connection's first ReadyForQuery; it may
// append an answer to peer.wbuf. true once the server is ready for queries.
fn (mut peer PgPeer) login(mut p PgPool, t u8, body []u8) !bool {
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
			pg_put_cstr(mut peer.wbuf, p.spec.password)
			pg_seal(mut peer.wbuf, at)
		}
		5 {
			if body.len < 8 {
				return error('postgres: a short MD5 request')
			}
			inner := md5.hexhash(p.spec.password + p.spec.user)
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
			final := peer.scram_final(mut p, body[4..].bytestr())!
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
// salted password costs `i` rounds of PBKDF2; a pool derives it once per salt.
fn (mut peer PgPeer) scram_final(mut p PgPool, server_first string) !string {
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
	if p.salt_of != key {
		// shortcut: the password is not SASLprep-normalised, which only matters for non-ASCII ones
		p.salted = pbkdf2.key(p.spec.password.bytes(), base64.decode(salt), iter, 32, sha256.new())!
		p.salt_of = key
	}
	peer.salted = p.salted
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
