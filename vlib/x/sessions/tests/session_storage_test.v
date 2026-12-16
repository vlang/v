import net.http
import veb
import time
import x.sessions
import x.sessions.veb_middleware

struct PreSessionContext {
	veb.Context
	sessions.CurrentSession[string]
}

fn test_explicit_save_creates_session_in_both_modes() {
	for save_uninitialized in [false, true] {
		mut s := sessions.Sessions[string]{
			secret:             'pre-session-secret'.bytes()
			store:              sessions.MemoryStore[string]{}
			save_uninitialized: save_uninitialized
		}
		mut ctx := PreSessionContext{}
		s.save(mut ctx, 'saved')!
		assert ctx.session_id != ''
		assert ctx.session_data == ?string('saved')
		assert s.get(ctx)! == 'saved'
		cookies := ctx.res.cookies()
		assert cookies.len == 1
		sid, valid := sessions.verify_session_id(cookies[0].value, s.secret)
		assert valid
		assert sid == ctx.session_id
	}
}

fn test_middleware_only_creates_pre_session_when_enabled() {
	for save_uninitialized in [false, true] {
		mut s := sessions.Sessions[string]{
			secret:             'pre-session-secret'.bytes()
			store:              sessions.MemoryStore[string]{}
			save_uninitialized: save_uninitialized
		}
		middleware := veb_middleware.create[string, PreSessionContext](mut s)
		mut ctx := PreSessionContext{}
		assert middleware.handler(mut ctx)
		assert ctx.session_data == none
		if save_uninitialized {
			assert ctx.session_id != ''
			assert ctx.res.cookies().len == 1
		} else {
			assert ctx.session_id == ''
			assert ctx.res.cookies().len == 0
		}
		pre_session_id := ctx.session_id
		s.save(mut ctx, 'saved')!
		assert ctx.session_data == ?string('saved')
		assert s.get(ctx)! == 'saved'
		assert ctx.res.cookies().len == 1
		if save_uninitialized {
			assert ctx.session_id == pre_session_id
		}
	}
}

fn test_save_replaces_invalid_cookie_in_both_modes() {
	for save_uninitialized in [false, true] {
		mut s := sessions.Sessions[string]{
			secret:             'pre-session-secret'.bytes()
			store:              sessions.MemoryStore[string]{}
			save_uninitialized: save_uninitialized
		}
		mut ctx := PreSessionContext{}
		ctx.req.add_cookie(http.Cookie{ name: 'sid', value: 'invalid.signature' })
		s.save(mut ctx, 'saved')!
		assert ctx.session_id != ''
		assert ctx.session_id != 'invalid'
		assert s.get(ctx)! == 'saved'
	}
}

struct FailingSaveStore {}

fn (mut store FailingSaveStore) get(sid string, max_age time.Duration) !string {
	_ = sid
	_ = max_age
	return error('missing')
}

fn (mut store FailingSaveStore) destroy(sid string) ! {
	_ = sid
}

fn (mut store FailingSaveStore) set(sid string, val string) ! {
	_ = sid
	_ = val
	return error('cannot save')
}

fn test_save_propagates_store_errors_without_updating_context_data() {
	mut s := sessions.Sessions[string]{
		secret: 'pre-session-secret'.bytes()
		store:  FailingSaveStore{}
	}
	mut ctx := PreSessionContext{}
	s.save(mut ctx, 'saved') or {
		assert err.msg() == 'cannot save'
		assert ctx.session_data == none
		return
	}
	assert false, 'save must propagate store errors'
}

struct ResaveContext {
	veb.Context
	sessions.CurrentSession[string]
}

fn test_resave_replaces_a_pre_session_cookie_and_preserves_other_cookies() {
	mut s := sessions.Sessions[string]{
		secret:             'resave-secret'.bytes()
		store:              sessions.MemoryStore[string]{}
		save_uninitialized: true
		cookie_options:     sessions.CookieOptions{ cookie_name: 'custom_sid' }
	}
	mut ctx := ResaveContext{}
	ctx.set_cookie(http.Cookie{ name: 'theme', value: 'dark', path: '/' })
	old_sid := s.set_session_id(mut ctx)
	s.resave(mut ctx, 'authenticated')!
	assert ctx.session_id != old_sid
	assert s.get(ctx)! == 'authenticated'
	cookies := ctx.res.cookies()
	assert cookies.len == 2
	assert cookies[0].name == 'theme'
	assert cookies[0].value == 'dark'
	assert cookies[0].path == '/'
	assert cookies[1].name == 'custom_sid'
	new_sid, valid := sessions.verify_session_id(cookies[1].value, s.secret)
	assert valid
	assert new_sid == ctx.session_id
}

fn test_resave_rotates_session_id_and_destroys_old_data() {
	for save_uninitialized in [false, true] {
		mut s := sessions.Sessions[string]{
			secret:             'resave-secret'.bytes()
			store:              sessions.MemoryStore[string]{}
			save_uninitialized: save_uninitialized
		}
		mut ctx := ResaveContext{}
		old_sid := s.set_session_id(mut ctx)
		s.save(mut ctx, 'anonymous')!
		old_cookie := ctx.res.cookies()[0].value
		ctx.res = http.Response{}

		s.resave(mut ctx, 'authenticated')!

		assert ctx.session_id != old_sid
		assert ctx.session_data == ?string('authenticated')
		assert s.get(ctx)! == 'authenticated'
		cookies := ctx.res.cookies()
		assert cookies.len == 1
		new_sid, valid := sessions.verify_session_id(cookies[0].value, s.secret)
		assert valid
		assert new_sid == ctx.session_id
		mut old_ctx := ResaveContext{}
		old_ctx.req.add_cookie(http.Cookie{ name: 'sid', value: old_cookie })
		if _ := s.get(old_ctx) {
			assert false, 'old session data must be destroyed'
		}
	}
}

fn test_resave_creates_session_without_existing_id() {
	for save_uninitialized in [false, true] {
		mut s := sessions.Sessions[string]{
			secret:             'resave-secret'.bytes()
			store:              sessions.MemoryStore[string]{}
			save_uninitialized: save_uninitialized
		}
		mut ctx := ResaveContext{}
		s.resave(mut ctx, 'authenticated')!
		assert ctx.session_id != ''
		assert ctx.session_data == ?string('authenticated')
		assert s.get(ctx)! == 'authenticated'
		assert ctx.res.cookies().len == 1
	}
}

struct FailingResaveStore {
	fail_destroy bool
}

fn (mut store FailingResaveStore) get(sid string, max_age time.Duration) !string {
	_ = sid
	_ = max_age
	return error('missing')
}

fn (mut store FailingResaveStore) destroy(sid string) ! {
	_ = sid
	if store.fail_destroy {
		return error('cannot destroy')
	}
}

fn (mut store FailingResaveStore) set(sid string, val string) ! {
	_ = sid
	_ = val
	return error('cannot save')
}

fn test_resave_propagates_store_errors() {
	mut s := sessions.Sessions[string]{
		secret: 'resave-secret'.bytes()
		store:  FailingResaveStore{}
	}
	mut ctx := ResaveContext{}
	s.resave(mut ctx, 'authenticated') or {
		assert err.msg() == 'cannot save'
		return
	}
	assert false, 'resave must propagate store errors'
}

fn test_resave_rotates_session_id_from_request_cookie() {
	mut s := sessions.Sessions[string]{
		secret: 'resave-secret'.bytes()
		store:  sessions.MemoryStore[string]{}
	}
	mut original := ResaveContext{}
	old_sid := s.set_session_id(mut original)
	s.save(mut original, 'anonymous')!
	mut ctx := ResaveContext{}
	ctx.req.add_cookie(http.Cookie{ name: 'sid', value: original.res.cookies()[0].value })
	s.resave(mut ctx, 'authenticated')!
	assert ctx.session_id != old_sid
	assert ctx.res.cookies().len == 1
	assert s.get(ctx)! == 'authenticated'
	if _ := s.get(original) {
		assert false, 'old session data must be destroyed'
	}
}

fn test_resave_aborts_when_old_session_cannot_be_destroyed() {
	mut s := sessions.Sessions[string]{
		secret: 'resave-secret'.bytes()
		store:  FailingResaveStore{ fail_destroy: true }
	}
	mut ctx := ResaveContext{}
	old_sid := s.set_session_id(mut ctx)
	ctx.res = http.Response{}
	s.resave(mut ctx, 'authenticated') or {
		assert err.msg() == 'cannot destroy'
		assert ctx.session_id == old_sid
		assert ctx.res.cookies().len == 0
		return
	}
	assert false, 'resave must propagate destroy errors'
}

const store_max_age = time.second

pub struct User {
	name string
	age  int
}

const store_user = User{
	name: 'john'
	age:  99
}

fn test_store_set() {
	mut store := sessions.MemoryStore[User]{}
	store.set('a', store_user)!

	// check if created at time is not empty
	assert store.data['a'].created_at != time.Time{}
	assert store.data['a'].data == store_user

	first_created := store.data['a'].created_at
	store.set('a', User{ age: 99 })!

	assert store.data['a'].created_at == first_created
	assert store.data['a'].data.age == 99
}

fn test_store_get() {
	mut store := sessions.MemoryStore[User]{}
	store.set('a', store_user)!

	if data := store.get('a', store_max_age) {
		assert data == store_user
	} else {
		assert false, 'session data should not be none'
	}
}

fn test_store_session_expired() {
	mut store := sessions.MemoryStore[User]{
		data: {
			'a': sessions.MemoryStoreSessions[User]{
				created_at: time.now().add(-2 * store_max_age)
				data:       store_user
			}
		}
	}

	if _ := store.get('a', store_max_age) {
		assert false, 'session should be expired!'
	} else {
		assert err.msg() == 'session is expired'
	}
	assert store.data.len == 0
}

const session_secret = 'session_test'.bytes()

fn test_session_id() {
	unverified_sid, sid_with_hmac := sessions.new_session_id(session_secret)
	verified_sid, valid := sessions.verify_session_id(sid_with_hmac, session_secret)

	assert unverified_sid == verified_sid
	assert valid
}

fn test_forged_signature_rejected() {
	// Create a valid session ID
	sid, _ := sessions.new_session_id(session_secret)

	// Forge a cookie with valid session ID but invalid signature
	forged_cookie := '${sid}.INVALID_SIGNATURE'
	verified_sid, valid := sessions.verify_session_id(forged_cookie, session_secret)

	// Forged signature must be rejected
	assert !valid
	assert verified_sid == sid
}

fn test_wrong_secret_rejected() {
	// Create a session with one secret
	_, signed_cookie := sessions.new_session_id(session_secret)

	// Try to verify with a different secret
	wrong_secret := 'wrong_secret'.bytes()
	_, valid := sessions.verify_session_id(signed_cookie, wrong_secret)

	// Must be rejected when using wrong secret
	assert !valid
}

fn test_malformed_cookie_rejected() {
	// Cookie without signature separator
	_, valid1 := sessions.verify_session_id('just_a_session_id', session_secret)
	assert !valid1

	// Empty cookie
	_, valid2 := sessions.verify_session_id('', session_secret)
	assert !valid2

	// Cookie with empty parts
	_, valid3 := sessions.verify_session_id('.', session_secret)
	assert !valid3
}
