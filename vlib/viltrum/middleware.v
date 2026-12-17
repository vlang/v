module viltrum

import rand
import sync.stdatomic
import time
import viltrum.http1

// recover answers 500 and closes the connection when the rest of the chain wrote
// no response and deferred none (see Ctx.after). It cannot catch panics (V exits the process on one): run under a supervisor.
pub fn recover(mut c Ctx) {
	c.next()
	if !c.responded && !c.deferred {
		c.close()
		c.text(500, 'internal error')
	}
}

// gzip compresses text and JSON bodies of 256 bytes or more for clients that accept
// gzip (q-values honored). Register it before the handlers it should cover.
pub fn gzip(mut c Ctx) {
	http1.gzip_middleware(mut c)
}

// cors allows cross-origin requests from origin, with the defaults of CorsOptions.
pub fn cors(origin string) Handler {
	return cors_with(origins: [origin])
}

// CorsOptions configures cors_with. With one origin (or '*' among them) that value is
// sent as is; with several, the request's Origin is echoed only when it is listed,
// with Vary: Origin. Browsers refuse credentials with the origin '*'.
@[params]
pub struct CorsOptions {
pub:
	origins     []string = ['*']
	methods     []string = ['GET', 'POST', 'PUT', 'PATCH', 'DELETE', 'OPTIONS']
	headers     []string = ['Content-Type', 'Authorization']
	credentials bool
	max_age     int = 86400
}

// cors_with allows cross-origin requests as opts says and answers preflight requests
// (OPTIONS with Access-Control-Request-Method) itself. Any other OPTIONS reaches the
// routes. The header values are built here, once, so a request allocates nothing.
pub fn cors_with(opts CorsOptions) Handler {
	fixed := if '*' in opts.origins {
		'*'
	} else if opts.origins.len == 1 {
		opts.origins[0]
	} else {
		''
	}
	origins := opts.origins.clone()
	credentials := opts.credentials
	methods := opts.methods.join(', ')
	headers := opts.headers.join(', ')
	max_age := opts.max_age.str()
	return fn [fixed, origins, credentials, methods, headers, max_age] (mut c Ctx) {
		if fixed != '' {
			c.set_header('Access-Control-Allow-Origin', fixed)
		} else {
			c.set_header('Vary', 'Origin')
			if origin := c.header('Origin') {
				if origin in origins {
					// a view into the request, valid until the response is written
					c.set_header('Access-Control-Allow-Origin', origin)
				}
			}
		}
		if credentials {
			c.set_header('Access-Control-Allow-Credentials', 'true')
		}
		if c.method() == .options {
			if _ := c.header('Access-Control-Request-Method') {
				c.set_header('Access-Control-Allow-Methods', methods)
				if headers != '' {
					c.set_header('Access-Control-Allow-Headers', headers)
				}
				c.set_header('Access-Control-Max-Age', max_age)
				c.no_content(204)
				return
			}
		}
		c.next()
	}
}

// a random prefix per process keeps generated ids apart across restarts and instances
const rid_prefix = rand.u64()
const rid_count = stdatomic.new_atomic(u64(0))
const hex_digits = '0123456789abcdef'

// request_id echoes the request's X-Request-Id in the response when it is 1 to 128
// printable ASCII characters (0x21..0x7e); otherwise it generates one: a per-process
// random prefix and a counter, 16 hex digits each ("5f1c...-000000000000002a").
// Echoing allocates nothing (the value is a view into the request); a generated id
// allocates one 33-byte string and bumps one counter shared by all workers.
pub fn request_id(mut c Ctx) {
	if id := c.header('X-Request-Id') {
		if valid_request_id(id) {
			c.set_header('X-Request-Id', id)
			c.next()
			return
		}
	}
	mut count := unsafe { rid_count }
	n := count.add(1)
	p := unsafe { malloc_noscan(33) }
	put_hex(p, rid_prefix)
	unsafe {
		p[16] = `-`
	}
	put_hex(unsafe { p + 17 }, n)
	c.set_header('X-Request-Id', unsafe { tos(p, 33) })
	c.next()
}

fn valid_request_id(id string) bool {
	if id.len == 0 || id.len > 128 {
		return false
	}
	for b in id {
		if b < 0x21 || b > 0x7e {
			return false
		}
	}
	return true
}

// put_hex writes v as 16 lowercase hex digits at p.
fn put_hex(p &u8, v u64) {
	for k in 0 .. 16 {
		unsafe {
			p[k] = hex_digits[int((v >> (60 - 4 * k)) & 0xf)]
		}
	}
}

// logger prints one line per request. It formats and writes per request, so it
// allocates: leave it out of benchmarks. A deferred response (Ctx.after) is logged
// as "after", before it is written.
pub fn logger(mut c Ctx) {
	sw := time.new_stopwatch()
	c.next()
	// the engine answers 500 for a chain that wrote nothing
	status := if c.deferred {
		'after'
	} else if c.responded {
		c.status.str()
	} else {
		'500'
	}
	println('${c.method_name()} ${c.path()} ${status} ${sw.elapsed().microseconds()}us')
}
