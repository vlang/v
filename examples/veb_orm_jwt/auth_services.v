module main

import strconv
import time
import veb.auth
import x.crypto.jwt

const jwt_issuer = 'veb_orm_jwt'
const jwt_ttl_seconds = 3600
// A fixed verifier used to equalize login timing when the username is unknown.
const dummy_password_hash = 'pbkdf2-sha256$v1$600000$766c616e672d64756d6d792d70617373776f72642d73616c74$84073472e34c1db40fc75b61455a6be5bc505c84804af6359fcf9e471c81b67c'

struct UserClaims {
	jwt.StandardClaims
pub mut:
	name        string
	roles       string
	permissions string
}

fn (ctx &Context) bearer_token() string {
	auth_header := ctx.get_custom_header('Authorization') or { '' }
	if auth_header.starts_with('Bearer ') {
		return auth_header['Bearer '.len..].trim_space()
	}
	return ''
}

fn (mut app App) make_token(user User) !string {
	now := time.now().unix()
	claims := UserClaims{
		StandardClaims: jwt.StandardClaims{
			sub: user.id.str()
			iss: jwt_issuer
			iat: now
			exp: now + jwt_ttl_seconds
		}
		name:           user.username
	}
	return jwt.sign_with_secret(claims, app.jwt_secret, jwt.SignOptions{
		algorithm: .hs256
	})
}

fn (mut app App) verify_token(token string) !UserClaims {
	if token == '' {
		return error('missing token')
	}
	verified := jwt.verify_with_secret[UserClaims](token, app.jwt_secret, jwt.VerifyOptions{
		algorithm:       .hs256
		expected_issuer: jwt_issuer
	})!
	return verified.claims
}

fn claim_user_id(claims UserClaims) !int {
	sub := claims.sub or { return error('token has no subject') }
	return strconv.atoi(sub)
}

fn (mut app App) user_id_from_bearer(mut ctx Context) !int {
	claims := app.verify_token(ctx.bearer_token())!
	return claim_user_id(claims)
}

fn (mut app App) service_auth(username string, password string) !string {
	users := sql app.db {
		select from User where username == username
	}!
	if users.len == 0 {
		auth.compare_password_with_hash(password, '', dummy_password_hash)
		return error('invalid username or password')
	}
	user := users[0]
	if !auth.compare_password_with_hash(password, '', user.password_hash) {
		return error('invalid username or password')
	}
	if !user.active {
		return error('user is not active')
	}
	return app.make_token(user)
}
