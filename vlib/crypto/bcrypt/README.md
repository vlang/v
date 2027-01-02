## Description

`crypto.bcrypt` implements the bcrypt password hash, which is based on the
Blowfish cipher and deliberately slow to make brute-force attacks expensive.
Hashes use the standard `$2a$<cost>$<salt><hash>` encoding.

- `bcrypt.generate_from_password(password, cost) !string` returns an encoded
  hash with a fresh random salt. The key setup runs `2^cost` rounds. A cost
  below `bcrypt.min_cost` selects `bcrypt.default_cost`. A cost above
  `bcrypt.max_cost` returns an error.
- `bcrypt.compare_hash_and_password(password, hashed_password) !` returns
  successfully only when the password matches the hash. To protect against
  crafted hash strings that request unbounded work, verification rejects costs
  above `bcrypt.max_verify_cost` (16).
- `bcrypt.generate_salt() string` returns 16 raw random bytes as a string.

```v
import crypto.bcrypt

fn main() {
	password := 'correct horse battery staple'.bytes()
	hashed := bcrypt.generate_from_password(password, bcrypt.default_cost) or { panic(err) }
	bcrypt.compare_hash_and_password(password, hashed.bytes()) or { panic(err) }
}
```
