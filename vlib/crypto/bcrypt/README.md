## Description

`crypto.bcrypt` implements the bcrypt password hash, which is based on the
Blowfish cipher and deliberately slow to make brute-force attacks expensive.
Hashes use the standard `$2a$<cost>$<salt><hash>` encoding.

- `bcrypt.generate_from_password(password, cost) !string` returns an encoded
  hash with a fresh random salt; `cost` is a power of two work factor between
  `bcrypt.min_cost` and `bcrypt.max_cost` (`bcrypt.default_cost` is a good
  starting point).
- `bcrypt.compare_hash_and_password(password, hashed_password) !` returns
  successfully only when the password matches the hash.
- `bcrypt.generate_salt() string` returns an encoded random salt.

```v
import crypto.bcrypt

fn main() {
	password := 'correct horse battery staple'.bytes()
	hashed := bcrypt.generate_from_password(password, bcrypt.default_cost) or { panic(err) }
	bcrypt.compare_hash_and_password(password, hashed.bytes()) or { panic(err) }
}
```
