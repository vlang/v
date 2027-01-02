module pg

import net
import net.urllib
import time
import viltrum.driver
import viltrum.engine

// viltrum.pg: the Postgres and Redis clients (App.postgres, App.redis, Ctx.db_query,
// Ctx.redis), each database a driver on the workers' event loops (docs/driver.md).
// Every worker keeps its own pool of connections to it, with queries pipelined on each
// connection; the design is docs/design/2.x-postgres.md, and the move onto the driver
// API docs/design/3.x-modules.md. Declaring a database (this file) and logging in
// (login.v) run at startup and once per connection; the client itself is client.v and
// its sockets client_linux.c.v.
//
// Redis runs on the same pools and connections: only the bytes differ. A command is
// RESP instead of Bind/Execute/Sync, AUTH and SELECT take the place of the login and
// the prepared statements, and a reply is one RESP value instead of messages up to a
// ReadyForQuery.

// Options tunes a database (App.postgres, App.redis). Counts are per worker.
pub struct Options {
pub:
	max_conns    int           = 4                // connections open to the database
	max_queue    int           = 1024             // queries waiting for room; past it they answer .busy
	max_pipeline int           = 32               // queries in flight on one connection
	timeout      time.Duration = 10 * time.second // from the query to its whole result
	max_result   int           = 1024 * 1024      // a query's result; past it the query answers .too_big
	// ca_file is a PEM file with the CA certificates the server's certificate must chain to
	// (sslmode=require, rediss://). Empty: the system's (or SSL_CERT_FILE's). Read once, at
	// startup.
	ca_file string
}

// Spec is a database resolved at startup (new_postgres, new_redis), the statements
// every connection to a Postgres prepares (App.prepare), and the driver it runs as.
@[heap]
pub struct Spec {
pub:
	addr     net.Addr // resolved at startup
	host     &engine.HostAddr = unsafe { nil }
	user     string
	password string
	database string // Redis: the database number SELECT picks, '' for 0
	opts     Options
	redis    bool
pub mut:
	tls   &engine.ClientTls = unsafe { nil } // nil: in the clear
	stmts []string
	id    int = -1 // the driver App.driver registered for it: Statement.db and Redis.id
}

// factory is the driver for spec, for App.driver. It reads spec when each worker
// starts, so statements prepared after it (App.prepare) are on every connection.
pub fn factory(spec &Spec) driver.DriverFactory {
	return fn [spec] (mut io driver.DriverIo) !driver.Driver {
		return new_client(spec, mut io)
	}
}

// new_postgres resolves a `postgres://user:password@host[:port]/database` URL once,
// at startup: the event loop never waits on DNS. sslmode=require, verify-ca and verify-full
// all mean TLS with the server's certificate checked, its name included.
pub fn new_postgres(url string, opts Options) !&Spec {
	if !url.starts_with('postgres://') && !url.starts_with('postgresql://') {
		return error('viltrum: a database URL starts with postgres:// (${url})')
	}
	u := urllib.parse(url)!
	who := u.user or { return error('viltrum: a database URL names its user (${url})') }
	if who.username == '' || u.hostname() == '' {
		return error('viltrum: a database URL is postgres://user:password@host[:port]/database')
	}
	tls := match u.query().get('sslmode') or { 'disable' } {
		'disable', 'allow', 'prefer' { false }
		'require', 'verify-ca', 'verify-full' { true }
		else {
			return error('viltrum: a database URL has an sslmode of Postgres (disable, require, ...)')
		}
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
	mut spec := &Spec{
		addr:     addrs[0]
		host:     engine.new_host_addr('${host}:${port}', addrs[0])
		user:     who.username
		password: who.password
		database: if db == '' { who.username } else { db }
		opts:     opts
	}
	spec.set_tls(u.hostname(), tls)!
	return spec
}

// set_tls loads what the connections to host share for TLS, when it is on.
fn (mut s Spec) set_tls(host string, on bool) ! {
	if on {
		s.tls = engine.new_client_tls(host, s.opts.ca_file, false)!
	} else if s.opts.ca_file != '' {
		return error('viltrum: ${host}: ca_file is for TLS: add sslmode=require to a postgres:// URL, or use rediss://')
	}
}

// new_redis resolves a `redis://[[user]:password@]host[:port][/db]` URL once, at
// startup; `rediss://` is the same over TLS. Each connection sends AUTH and SELECT first,
// when the URL asks for them.
pub fn new_redis(url string, opts Options) !&Spec {
	tls := url.starts_with('rediss://')
	if !tls && !url.starts_with('redis://') {
		return error('viltrum: a Redis URL starts with redis:// or rediss:// (${url})')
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
	mut spec := &Spec{
		addr:     addrs[0]
		host:     engine.new_host_addr('${host}:${port}', addrs[0])
		user:     user
		password: password
		database: if db == '0' { '' } else { db }
		opts:     opts
		redis:    true
	}
	spec.set_tls(u.hostname(), tls)!
	return spec
}
