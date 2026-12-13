## Description

`net.imap` is an IMAP client ([RFC 3501](https://tools.ietf.org/html/rfc3501))
with optional implicit TLS or STARTTLS. `imap.new_client(config)` connects to a
server, and authenticates when credentials are given. `Config` holds `server`,
`port` (`default_port` is 143, `default_ssl_port` is 993), `username`,
`password`, `ssl`, `starttls`, `timeout`, certificate settings and
`auth_method` (`.login` or `.plain`).

The module exposes typed responses: `Message` (sequence number, UID, flags,
envelope, body structure and fetched sections), `Address`, `BodyStructure` and
`Status`, sequence sets (`seq_all`, `seq_range`, `seq_set`, `parse_seq_set`)
and the modified UTF-7 helpers `utf7_encode` and `utf7_decode`.

Replace the example server and CA bundle path with the ones for your account.
The client checks the server certificate against the PEM bundle named by `verify`.

```v
import net.imap
import time

fn main() {
	config := imap.Config{
		server:                 'imap.example.com'
		port:                   imap.default_ssl_port
		username:               'user'
		password:               'secret'
		ssl:                    true
		starttls:               false
		timeout:                10 * time.second
		verify:                 '/etc/ssl/certs/ca-certificates.crt'
		cert:                   ''
		cert_key:               ''
		in_memory_verification: false
		allow_insecure_auth:    false
		auth_method:            .login
	}
	mut client := imap.new_client(config) or { panic(err) }
	println(client.is_open)
	client.logout() or { panic(err) }
}
```
