## Description

`net.smtp` is an SMTP client for sending mail, with optional implicit TLS or
STARTTLS, SASL PLAIN authentication and MIME attachments. `smtp.new_client(config)`
connects to a server, `Client.send(mail)` sends a message and `Client.quit()`
ends the session.

`Config` holds `server`, `port` (default 25), `username`, `password`, `from`,
`ssl`, `starttls`, `timeout`, certificate settings (`validate`, `verify`,
`in_memory_verification`) and `allow_insecure_auth`. A `Mail` stores the
headers and payload: `from`, `to`, `cc`, `bcc` (semicolon-separated mailbox
lists), `subject`, `body`, `body_type` (`.text` or `.html`), `attachments`,
`html` and `text` message parts.

```v
import net.smtp
import time

fn main() {
	config := smtp.Config{
		server:                 'smtp.example.com'
		username:               'user'
		password:               'secret'
		from:                   'user@example.com'
		ssl:                    false
		starttls:               false
		timeout:                10 * time.second
		verify:                 ''
		in_memory_verification: false
		allow_insecure_auth:    false
	}
	mut client := smtp.new_client(config) or { panic(err) }
	client.quit() or { panic(err) }
}
```
