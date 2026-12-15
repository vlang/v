# user

Module `user` provides user account information, similar to Go's `os/user`.

## API

- `user.User{ uid, gid, username, name, home_dir }`
- `user.current() !User`
- `user.lookup(name string) !User`
- `user.lookup_id(uid string) !User`

On Unix, `current()` uses the effective UID. If there is no matching passwd entry,
it returns a user with an empty GID and takes the login name and home from the environment.
`lookup_id` accepts decimal UIDs from 0 through 4294967295. Concurrent lookups use separate
buffers.

On Windows, only the current account can be looked up. The numeric UID and GID fields
are empty strings. Use the current login name with `lookup` or an empty string with
`lookup_id`.
