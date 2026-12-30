## Description

`net.smtp` is an SMTP client for sending mail, with optional implicit TLS or
STARTTLS, SASL PLAIN authentication and MIME attachments. `smtp.new_client(config)`
connects to a server, `Client.send(mail)` sends a message and `Client.quit()`
ends the session.

After a read or write failure, a malformed reply (shorter than 3 characters or with
a non-numeric code), an SMTP 421 reply, or a failed `QUIT`, the client closes the
connection. Use `Client.reconnect()` to start a new session.
If setup fails, the client closes the connection and you can retry `reconnect()`.
Calling `Client.quit()` on a disconnected client has no effect.

`Config` holds `server`, `port` (default 25), `username`, `password`, `from`,
`ssl`, `starttls`, `timeout`, certificate settings (`validate`, `verify`,
`in_memory_verification`) and `allow_insecure_auth`. A `Mail` stores the
headers and payload: `from`, `to`, `cc`, `bcc` (semicolon-separated mailbox
lists), `subject`, `body`, `body_type` (`.text` or `.html`), `attachments`,
`html` and `text` message parts.

For each recipient, the client accepts local delivery (250), forwarding (251) and
unverified recipients for which the server will attempt delivery (252).
It includes `MIME-Version: 1.0` in single-part and multipart messages.

Replace the example server and CA bundle path with the ones for your account.
The client checks the server certificate against the PEM bundle named by `verify`.

```v
import net.smtp
import time

fn main() {
	config := smtp.Config{
		server:                 'smtp.example.com'
		port:                   587
		username:               'user'
		password:               'secret'
		from:                   'user@example.com'
		ssl:                    false
		starttls:               true
		timeout:                10 * time.second
		verify:                 '/etc/ssl/certs/ca-certificates.crt'
		in_memory_verification: false
		allow_insecure_auth:    false
	}
	mut client := smtp.new_client(config) or { panic(err) }
	client.quit() or { panic(err) }
}
```
