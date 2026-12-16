import time
import x.sessions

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
