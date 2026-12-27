module sessions

import crypto.rand
import crypto.sha256
import crypto.hmac
import encoding.base64
import encoding.hex
import net.http
import time

const session_id_length = 32

// new_session_id creates and returns a random session id and its signed version.
// You can directly use the signed version as a cookie value
pub fn new_session_id(secret []u8) (string, string) {
	random := rand.bytes(session_id_length / 2) or {
		panic('new_session_id: failed to read random bytes: ${err}')
	}
	sid := hex.encode(random, hex.EncodeParams{})

	hashed := hmac.new(secret, sid.bytes(), sha256.sum, sha256.block_size)

	// separate session id and hmac with a `.`
	return sid, '${sid}.${base64.url_encode(hashed)}'
}

// verify_session_id verifies the signed session id with `secret`.
// This function returns the session id and if the session id is valid.
pub fn verify_session_id(raw_sid string, secret []u8) (string, bool) {
	parts := raw_sid.split('.')
	if parts.len != 2 {
		return '', false
	}

	sid := parts[0]
	actual_hmac := base64.url_decode(parts[1])

	new_hmac := hmac.new(secret, sid.bytes(), sha256.sum, sha256.block_size)
	// use `hmac.equal` to prevent leaking timing information
	return sid, hmac.equal(actual_hmac, new_hmac)
}

// CurrentSession contains the session data during a request.
// If you use veb you could embed it on your Context struct to have easy access to the session id and data.
// Usage example:
// ```v
// struct Context {
//     veb.Context
//     sessions.CurrentSessions[User]
// }
// ```
pub struct CurrentSession[T] {
pub mut:
	session_id   string
	session_data ?T
}

// CookieOptions contains the default settings for the cookie created in the `Sessions` struct.
pub struct CookieOptions {
pub:
	cookie_name string = 'sid'
	domain      string
	http_only   bool          = true
	path        string        = '/'
	same_site   http.SameSite = .same_site_strict_mode
	secure      bool
}

// Sessions can be used to easily integrate sessions with veb.
// This struct contains the store that holds all session data it also provides
// an easy way to manage sessions in your veb app.
// Usage example:
// ```v
// pub struct App {
// pub mut:
//     sessions &sessions.Sessions[User]
// }
// ```
@[heap]
pub struct Sessions[T] {
pub:
	secret         []u8 @[required]
	cookie_options CookieOptions
	// max age of session data and id, default is 30 days
	max_age time.Duration = time.hour * 24 * 30
	// create a session cookie in the middleware before any data is saved (pre-sessions).
	// Explicit save calls create a session in either mode.
	save_uninitialized bool
pub mut:
	store Store[T] @[required]
}

// set_session_id generates a new session id and sets its Set-Cookie header on the response.
// It replaces earlier response cookies with the session cookie name, preserving other cookies.
pub fn (mut s Sessions[T]) set_session_id[X](mut ctx X) string {
	sid, signed := new_session_id(s.secret)
	ctx.CurrentSession.session_id = sid

	// Middleware may have issued a pre-session cookie earlier in this response.
	cookies := ctx.res.header.values(.set_cookie)
	ctx.res.header.delete(.set_cookie)
	for cookie in cookies {
		if cookie.all_before('=').trim_space() != s.cookie_options.cookie_name {
			ctx.res.header.add(.set_cookie, cookie)
		}
	}
	ctx.set_cookie(http.Cookie{
		value:     signed
		max_age:   int(s.max_age / time.second)
		domain:    s.cookie_options.domain
		http_only: s.cookie_options.http_only
		name:      s.cookie_options.cookie_name
		path:      s.cookie_options.path
		same_site: s.cookie_options.same_site
		secure:    s.cookie_options.secure
	})
	// indicate that the response should not be cached: we don't want the session id cookie
	// to be cached by the browser, or any other agent
	// https://datatracker.ietf.org/doc/html/rfc7234#section-5.2.1.4
	ctx.res.header.add(.cache_control, 'no-cache="Set-Cookie"')

	return sid
}

// validate_session validates the current session, returns the session id and the validation status.
pub fn (mut s Sessions[T]) validate_session[X](ctx X) (string, bool) {
	cookie := ctx.get_cookie(s.cookie_options.cookie_name) or { return '', false }

	return verify_session_id(cookie, s.secret)
}

// get the data associated with the current session, if it exists.
pub fn (mut s Sessions[T]) get[X](ctx X) !T {
	sid := s.get_session_id(ctx) or { return error('cannot find session id') }
	return s.store.get(sid, s.max_age)!
}

// destroy the data for the current session.
pub fn (mut s Sessions[T]) destroy[X](mut ctx X) ! {
	if sid := s.get_session_id(ctx) {
		s.store.destroy(sid)!
		ctx.session_data = none
	}
}

// logout destroys the session and expires its cookie with the configured path and domain.
pub fn (mut s Sessions[T]) logout[X](mut ctx X) ! {
	s.destroy(mut ctx)!
	ctx.set_cookie(http.Cookie{
		name:      s.cookie_options.cookie_name
		value:     ''
		expires:   time.unix(0)
		domain:    s.cookie_options.domain
		path:      s.cookie_options.path
		secure:    s.cookie_options.secure
		http_only: s.cookie_options.http_only
		same_site: s.cookie_options.same_site
	})
}

// save stores `data` for the current session, creating a session if needed.
// save_uninitialized only controls whether middleware creates a session before data is saved.
pub fn (mut s Sessions[T]) save[X](mut ctx X, data T) ! {
	sid := s.get_session_id(ctx) or { s.set_session_id(mut ctx) }
	if _ := s.store.set(sid, data) {
		ctx.CurrentSession.session_data = data
	} else {
		return err
	}
}

// resave saves `data` for the current session and resets the session id.
// You should use this function when the authentication or authorization status changes
// e.g. when a user signs in or switches between accounts/permissions.
// This function also destroys the data associated to the old session id.
pub fn (mut s Sessions[T]) resave[X](mut ctx X, data T) ! {
	if sid := s.get_session_id(ctx) {
		if _ := s.store.destroy(sid) {
		} else {
			return err
		}
	}

	sid := s.set_session_id(mut ctx)
	if _ := s.store.set(sid, data) {
		ctx.CurrentSession.session_data = data
	} else {
		return err
	}
}

// get_session_id retrieves the current session id, if it is set.
// The HMAC signature is verified when extracting from cookies.
pub fn (s &Sessions[T]) get_session_id[X](ctx X) ?string {
	// first check session id from `ctx`
	sid_from_ctx := ctx.CurrentSession.session_id
	if sid_from_ctx != '' {
		return sid_from_ctx
	} else if cookie := ctx.get_cookie(s.cookie_options.cookie_name) {
		// check request headers for the session_id cookie and verify HMAC signature
		sid, valid := verify_session_id(cookie, s.secret)
		if valid {
			return sid
		}
		return none
	} else {
		// check the Set-Cookie headers on the response for a session id
		for cookie in ctx.res.cookies() {
			if cookie.name == s.cookie_options.cookie_name {
				sid, valid := verify_session_id(cookie.value, s.secret)
				if valid {
					return sid
				}
				return none
			}
		}

		// No session id is set
		return none
	}
}
