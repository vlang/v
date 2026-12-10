# x.crypto.otp

`x.crypto.otp` implements one-time passwords: HOTP (HMAC-based, RFC 4226) and
TOTP (time-based, RFC 6238), as used by authenticator apps and hardware tokens.

## Supported algorithms

- `SHA1` (the default, and what most authenticator apps use)
- `SHA256`
- `SHA512`

Codes are truncated to 6-8 decimal digits.

## Usage

```v
import time
import x.crypto.otp

fn main() {
	// Secrets from authenticator apps are unpadded base32.
	key := otp.new_key_from_base32('GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ')!
	code := key.totp(time.now())!
	println(code)
	println(key.validate_totp(code, time.now()))
	// Accept the previous and next time step too, for clock skew.
	println(key.validate_totp_window(code, time.now(), 1))
	// The otpauth:// URI that an authenticator app scans.
	println(key.provisioning_uri())
}
```

A fresh secret can be generated with `otp.generate_secret(20)!`, which returns
20 random bytes as unpadded base32.

## Security notes

- A one-time password is only as strong as the number of guesses an attacker is
  allowed. Always rate limit validation attempts, and prefer
  `validate_totp_window` with the smallest window that tolerates your clock skew:
  each extra step multiplies the guesses accepted.
- Codes are compared in constant time, but the shared secret must still be kept
  secret. It cannot be hashed: validation recomputes the HMAC with the same
  secret, so store it encrypted or in an access-controlled store (or an HSM),
  and make it available only during verification. Never log it.
- These helpers are stateless: they do not prevent replay. After a code is
  accepted, remember the used time step (TOTP) or counter (HOTP) and reject a
  second use, as RFC 6238 section 5.2 requires.
- HOTP counters must be stored and incremented after every successful use;
  reusing a counter re-accepts an old code.
