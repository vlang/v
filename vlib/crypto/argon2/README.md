## Description

`crypto.argon2` implements Argon2, the memory-hard password hashing function
standardized in [RFC 9106](https://tools.ietf.org/html/rfc9106). Its cost is
controlled by time, memory and parallelism, which makes large-scale brute
force expensive.

- `argon2.generate_from_password(password) !string` hashes with
  `default_params()`.
- `argon2.generate_from_password_with_params(password, params) !string` lets
  you choose `Params{time, memory, threads, key_len, salt_len}`.
- `argon2.compare_hash_and_password(password, encoded_hash) !` verifies a
  password against an encoded hash.
- `argon2.key`, `argon2.id_key` and `argon2.d_key` derive raw keys for the
  Argon2i, Argon2id and Argon2d variants from a password, salt and cost
  parameters.

```v
import crypto.argon2

fn main() {
	password := 'correct horse battery staple'.bytes()
	params := argon2.Params{
		time:     1
		memory:   1024
		threads:  1
		key_len:  32
		salt_len: 16
	}
	hashed := argon2.generate_from_password_with_params(password, params) or {
		panic(err)
	}
	argon2.compare_hash_and_password(password, hashed.bytes()) or { panic(err) }
}
```
