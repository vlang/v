module smtp

/*
*
* smtp module
* Created by: nedimf (07/2020)
*/
import net
import net.ssl
import net.sasl
import net.urllib
import encoding.base64
import strings
import time
import io
import rand

const recv_size = 128

enum ReplyCode {
	ready         = 220
	close         = 221
	auth_ok       = 235
	action_ok     = 250
	will_forward  = 251
	cannot_verify = 252
	mail_start    = 354
}

pub enum BodyType {
	text
	html
}

// Message stores one body variant and optional attachments for a Mail.
pub struct Message {
pub:
	body        string
	attachments []Attachment
}

// Config stores the settings used to connect a new SMTP client. TLS
// certificates are validated by default and require `verify` to name a PEM CA
// bundle; set `in_memory_verification` when it contains PEM data. Credentials
// are refused without TLS unless `allow_insecure_auth` enables cleartext auth.
// They are sent with SASL PLAIN (RFC 4616): with a `username`, `password` must
// not be empty, and neither may contain a NUL byte or invalid UTF-8.
// Setting `validate` to false disables certificate chain and hostname checks.
pub struct Config {
pub:
	server                 string
	port                   int = 25
	username               string
	password               string
	from                   string
	ssl                    bool
	starttls               bool
	timeout                time.Duration
	validate               bool = true
	verify                 string
	in_memory_verification bool
	allow_insecure_auth    bool
}

pub struct Client {
	Config
mut:
	conn     net.TcpConn
	ssl_conn &ssl.SSLConn = unsafe { nil }
	reader   ?&io.BufferedReader
pub mut:
	is_open   bool
	encrypted bool
}

// Mail stores the message headers and MIME payload sent by Client.send.
// Top-level attachments are included alongside those of the text and HTML variants.
// `to`, `cc`, and `bcc` are semicolon-separated mailbox lists. Client.send
// uses all three lists as SMTP envelope recipients, writes non-empty `To` and
// `Cc` headers, and omits `Bcc` from the message data.
pub struct Mail {
pub:
	from        string
	to          string
	cc          string
	bcc         string
	date        time.Time = time.now()
	subject     string
	body_type   BodyType
	body        string
	attachments []Attachment
	html        Message
	text        Message
	boundary    string
}

// Attachment is a MIME attachment. CR and LF are removed from its filename and cid.
// Filename quotes and backslashes are escaped when writing the MIME parameter.
pub struct Attachment {
pub:
	cid      string
	filename string
	bytes    []u8
}

// new_client greets the server with the local address literal, repeating EHLO after STARTTLS.
pub fn new_client(config Config) !&Client {
	mut c := &Client{
		Config: config
	}
	c.reconnect()!
	return c
}

fn validate_config(config Config) ! {
	if config.ssl && config.starttls {
		return error('Can not use both implicit SSL and STARTTLS')
	}
	if (config.ssl || config.starttls) && config.validate && config.verify == '' {
		return error('smtp: TLS certificate validation requires a CA bundle in `verify`')
	}
	if config.username != '' && !config.ssl && !config.starttls && !config.allow_insecure_auth {
		return error('smtp: refusing to send credentials without TLS; set `allow_insecure_auth` to opt in')
	}
}

// reconnect reconnects to the SMTP server if the connection was closed
pub fn (mut c Client) reconnect() ! {
	if c.is_open {
		return error('Already connected to server')
	}
	validate_config(c.Config)!

	mut conn := net.dial_tcp('${c.server}:${c.port}') or {
		return error('Connecting to server failed')
	}
	if c.timeout != 0 {
		conn.set_read_timeout(c.timeout)
		conn.set_write_timeout(c.timeout)
	}
	c.conn = conn
	// Until setup succeeds, reconnect owns cleanup for every failure path.
	defer {
		if !c.is_open {
			c.close_transport() or {}
		}
	}

	if c.ssl || c.encrypted {
		c.encrypted = false
		c.connect_ssl()!
	} else {
		c.reader = io.new_buffered_reader(reader: c.conn)
	}

	c.expect_reply(.ready) or { return error('Received invalid response from server') }
	c.send_ehlo() or { return error('Sending EHLO packet failed') }

	if c.starttls && !c.encrypted {
		c.send_starttls() or { return error('Sending STARTTLS failed') }
	}

	c.send_auth() or {
		return error('Authenticating to server failed')
	}
	c.is_open = true
}

// send sends an email to every mailbox in config.to, config.cc, and config.bcc.
// Recipient lists are semicolon-separated; Bcc mailboxes are envelope-only and
// are not exposed in the message headers.
// A rejected recipient or DATA command resets the transaction before the next send.
pub fn (mut c Client) send(config Mail) ! {
	if !c.is_open {
		return error('Disconnected from server')
	}
	from := if config.from != '' { config.from } else { c.from }
	c.send_mailfrom(from) or {
		return error('Sending mailfrom failed: ${err}')
	}
	c.send_mailto(config.to) or {
		c.reset_transaction()
		return error('Sending mailto (to) failed: ${err}')
	}
	c.send_mailto(config.cc) or {
		c.reset_transaction()
		return error('Sending mailto (cc) failed: ${err}')
	}
	c.send_mailto(config.bcc) or {
		c.reset_transaction()
		return error('Sending mailto (bcc) failed: ${err}')
	}
	c.send_data() or {
		c.reset_transaction()
		return error('Sending mail data failed: ${err}')
	}
	mail := Mail{
		...config
		from:     from
		boundary: rand.uuid_v4()
	}
	c.send_body(mail) or {
		return error('Sending mail body failed: ${err}')
	}
}

fn (mut c Client) reset_transaction() {
	if !c.is_open {
		return
	}
	c.send_str('RSET\r\n') or { return }
	c.expect_reply(.action_ok) or { c.disconnect() or {} }
}

// quit closes the connection even when the server fails to acknowledge QUIT.
// Calling quit on a disconnected client has no effect.
pub fn (mut c Client) quit() ! {
	if !c.is_open {
		return
	}
	c.send_str('QUIT\r\n') or {
		// send_str already releases the connection on a write failure; make
		// the cleanup explicit so quit never leaves is_open set.
		c.disconnect() or {}
		return err
	}
	c.expect_reply(.close) or {
		c.disconnect() or {}
		return err
	}
	c.disconnect()!
}

fn (mut c Client) disconnect() ! {
	if !c.is_open {
		return
	}
	c.is_open = false
	c.close_transport()!
}

fn (mut c Client) close_transport() ! {
	c.reader = none
	if c.encrypted {
		c.encrypted = false
		// SSLConn.connect borrows the TCP socket, so we still own it.
		c.ssl_conn.shutdown() or {
			c.conn.close() or {}
			return err
		}
	}
	c.conn.close()!
}

fn (mut c Client) connect_ssl() ! {
	c.ssl_conn = ssl.new_ssl_conn(
		validate:               c.validate
		verify:                 c.verify
		in_memory_verification: c.in_memory_verification
	) or {
		return error('Creating TLS connection failed: ${err}')
	}
	tls_hostname := normalize_tls_hostname(c.server)
	c.ssl_conn.connect(mut c.conn, tls_hostname) or {
		return error('Connecting to server using TLS failed: ${err}')
	}

	c.reader = io.new_buffered_reader(reader: c.ssl_conn)
	c.encrypted = true
}

fn normalize_tls_hostname(hostname string) string {
	if hostname.len > 2 && hostname[0] == `[` && hostname[hostname.len - 1] == `]` {
		return hostname[1..hostname.len - 1]
	}
	return hostname
}

// expect_reply checks the final reply against the codes allowed for this command.
fn (mut c Client) expect_reply(expected ...ReplyCode) ! {
	mut str := ''
	for {
		str = c.reader or {
			c.disconnect() or {}
			return error('the Client.reader field is not set')
		}.read_line() or {
			c.disconnect() or {}
			return err
		}
		if str.len < 3 || !str[..3].bytes().all(it.is_digit()) {
			// A line without a 3-digit code is not a usable reply; the connection
			// cannot be trusted to stay in sync, so release it like a read failure.
			c.disconnect() or {}
			return error('Invalid SMTP response: ${str}')
		}

		if str.len > 3 && str[3] == `-` {
			continue
		} else {
			break
		}
	}

	$if smtp_debug ? {
		eprintln('\n\n[RECV]')
		eprint(str)
	}

	status := str[..3].int()
	if status == 421 {
		// The server is closing the transmission channel.
		c.disconnect() or {}
	}
	if !expected.any(int(it) == status) {
		return error('Received unexpected status code ${status}, expecting ${expected.map(it.str()).join(' or ')}')
	}
}

@[inline]
fn (mut c Client) send_str(s string) ! {
	$if smtp_debug ? {
		eprintln('\n\n[SEND START]')
		eprint(s.trim_space())
		eprintln('\n[SEND END]')
	}

	if c.encrypted {
		c.ssl_conn.write(s.bytes()) or {
			c.disconnect() or {}
			return err
		}
	} else {
		c.conn.write(s.bytes()) or {
			c.disconnect() or {}
			return err
		}
	}
}

@[inline]
fn (mut c Client) send_ehlo() ! {
	host, _ := net.split_address(c.conn.addr()!.str())!
	literal := if host.contains(':') { '[IPv6:${host.all_before('%')}]' } else { '[${host}]' }
	c.send_str('EHLO ${literal}\r\n')!
	c.expect_reply(.action_ok)!
}

@[inline]
fn (mut c Client) send_starttls() ! {
	c.send_str('STARTTLS\r\n')!
	c.expect_reply(.ready)!
	c.connect_ssl()!
	c.send_ehlo()!
}

@[inline]
fn (mut c Client) send_auth() ! {
	if c.username.len == 0 {
		return
	}
	if !c.encrypted && !c.allow_insecure_auth {
		return error('smtp: refusing to send credentials without TLS; set `allow_insecure_auth` to opt in')
	}
	plain := sasl.encode_plain(authcid: c.username, password: c.password)!
	auth := 'AUTH PLAIN ${base64.encode_str(plain)}\r\n'
	c.send_str(auth)!
	c.expect_reply(.auth_ok)!
}

// envelope_addr extracts the bare mailbox from an address that may include a
// display name, for the SMTP envelope (`MAIL FROM:` / `RCPT TO:`), which only
// accepts a bare mailbox (RFC 5321).
fn envelope_addr(s string) string {
	_, addr_spec := split_mailbox(s)
	return addr_spec
}

// split_mailbox splits an RFC 5322 mailbox into a (display_name, addr_spec) pair.
// An angle-addr `<addr>` outside quoted strings and comments is the separator.
//
//   'User <a@ex.com>'            ->  Option('User'), 'a@ex.com'
//   'a@ex.com'                   ->  Option(none), 'a@ex.com'
//   '"a<b"@example.com'          ->  Option(none), '"a<b"@example.com'
//   'John "The Boss" <j@ex.com>' ->  Option('John "The Boss"'), 'j@ex.com'
fn split_mailbox(s string) (?string, string) {
	trimmed := strip_crlf(s.trim_space())
	open_at := index_unquoted(trimmed, `<`, 0) or {
		return none, strip_addr_spec_comments(trimmed)
	}
	close_at := index_unquoted(trimmed, `>`, open_at + 1) or {
		return none, trimmed
	}
	addr := strip_addr_spec_comments(trimmed[open_at + 1..close_at])
	raw_name := strip_unquoted_comments(trimmed[..open_at])
	name := if unquote_name(raw_name) != raw_name {
		// Preserve the enclosing quoted-string until formatting so encoded-word
		// looking text inside it cannot be mistaken for RFC 2047 syntax.
		raw_name
	} else {
		if decoded := decode_rfc5322_quoted_phrase(raw_name) {
			// Keep the decoded phrase marked as literal text. In particular, a
			// quoted word that resembles an encoded-word must not be reinterpreted.
			quote_name(decoded)
		} else {
			raw_name
		}
	}
	display_name := if name == '' { none } else { name }
	return display_name, addr
}

// strip_crlf removes CR and LF characters from s, preventing header or
// protocol injection when the value is later placed into SMTP DATA.
fn strip_crlf(s string) string {
	return s.replace('\r', '').replace('\n', '')
}

// index_unquoted returns the index of the first byte `what` outside quoted
// strings and comments, starting from `start`. Returns none if not found.
fn index_unquoted(s string, what u8, start int) ?int {
	mut i := start
	for i < s.len {
		if s[i] == `"` {
			i = skip_quoted_string(s, i)
		} else if s[i] == `(` {
			i = skip_comment(s, i)
		} else if s[i] == what {
			return i
		} else {
			i++
		}
	}
	return none
}

// skip_comment returns the index just past the RFC 5322 comment starting at
// s[start], honoring nested comments and quoted-pairs. Returns s.len if the
// comment is unterminated.
fn skip_comment(s string, start int) int {
	mut depth := 1
	mut i := start + 1
	for i < s.len {
		if s[i] == `\\` && i + 1 < s.len {
			i += 2
		} else if s[i] == `(` {
			depth++
			i++
		} else if s[i] == `)` {
			depth--
			i++
			if depth == 0 {
				return i
			}
		} else {
			i++
		}
	}
	return s.len
}

// strip_unquoted_comments removes RFC 5322 comments from a display-name
// phrase while preserving parentheses that were inside a quoted-string.
fn strip_unquoted_comments(s string) string {
	mut out := []u8{cap: s.len}
	mut i := 0
	for i < s.len {
		if s[i] == `"` {
			end := skip_quoted_string(s, i)
			out << s[i..end].bytes()
			i = end
			continue
		}
		if s[i] == `(` {
			for out.len > 0 && out.last() in [` `, `\t`] {
				out.delete_last()
			}
			i = skip_comment(s, i)
			for i < s.len && s[i] in [` `, `\t`] {
				i++
			}
			if out.len > 0 && i < s.len {
				out << ` `
			}
			continue
		}
		out << s[i]
		i++
	}
	return out.bytestr().trim_space()
}

// strip_addr_spec_comments removes comments and their surrounding whitespace
// outside quoted strings so an RFC 5322 mailbox can be used as an RFC 5321
// envelope address.
fn strip_addr_spec_comments(s string) string {
	mut out := []u8{cap: s.len}
	mut i := 0
	mut had_comment := false
	for i < s.len {
		if s[i] == `"` {
			end := skip_quoted_string(s, i)
			out << s[i..end].bytes()
			i = end
			continue
		}
		if s[i] == `(` {
			had_comment = true
			for out.len > 0 && out.last() in [` `, `\t`, `\r`, `\n`] {
				out.delete_last()
			}
			i = skip_comment(s, i)
			for i < s.len && s[i] in [` `, `\t`, `\r`, `\n`] {
				i++
			}
			continue
		}
		out << s[i]
		i++
	}
	if !had_comment {
		return out.bytestr()
	}
	// CFWS can surround addr-spec tokens as well as comments. Once a comment
	// establishes that this is an RFC 5322 form, compact the remaining external
	// whitespace for its RFC 5321 envelope spelling.
	without_comments := out.bytestr()
	mut compact := []u8{cap: out.len}
	i = 0
	for i < without_comments.len {
		if without_comments[i] == `"` {
			end := skip_quoted_string(without_comments, i)
			compact << without_comments[i..end].bytes()
			i = end
			continue
		}
		if without_comments[i] !in [` `, `\t`, `\r`, `\n`] {
			compact << without_comments[i]
		}
		i++
	}
	return compact.bytestr()
}

// unquote_name decodes a display name that is a single quoted-string,
// removing the surrounding quotes and decoding quoted-pairs (RFC 5322 #3.2.1).
// Non-quoted or malformed names are returned unchanged.
fn unquote_name(name string) string {
	trimmed := name.trim_space()
	if trimmed.len < 2 || trimmed[0] != `"` {
		return trimmed
	}
	end := skip_quoted_string(trimmed, 0)
	if end != trimmed.len || trimmed[end - 1] != `"` {
		return trimmed // not a single, well-formed quoted-string
	}
	mut sb := strings.new_builder(trimmed.len)
	mut i := 1
	for i < end - 1 {
		if trimmed[i] == `\\` && i + 1 < trimmed.len {
			sb.write_u8(trimmed[i + 1])
			i += 2
		} else {
			sb.write_u8(trimmed[i])
			i++
		}
	}
	return sb.str()
}

fn quote_name(name string) string {
	escaped := name.replace('\\', '\\\\').replace('"', '\\"')
	return '"${escaped}"'
}

// skip_quoted_string returns the index just past the quoted-string starting
// at s[start], honoring quoted-pairs (`\\X`). Returns s.len if unterminated.
fn skip_quoted_string(s string, start int) int {
	mut i := start + 1
	for i < s.len {
		if s[i] == `\\` && i + 1 < s.len {
			i += 2
		} else if s[i] == `"` {
			return i + 1
		} else {
			i++
		}
	}
	return s.len
}

fn (mut c Client) send_mailfrom(from string) ! {
	c.send_str('MAIL FROM:<${envelope_addr(from)}>\r\n')!
	c.expect_reply(.action_ok)!
}

fn (mut c Client) send_mailto(to string) ! {
	for rcpt in split_recipient_list(to) {
		addr := envelope_addr(rcpt)
		if addr == '' {
			continue
		}
		c.send_str('RCPT TO:<${addr}>\r\n')!
		c.expect_reply(.action_ok, .will_forward, .cannot_verify)!
	}
}

// split_recipient_list splits the module's semicolon-delimited mailbox list
// without treating semicolons inside RFC 5322 quoted strings or comments as
// delimiters.
fn split_recipient_list(raw string) []string {
	mut recipients := []string{}
	mut start := 0
	mut i := 0
	for i < raw.len {
		if raw[i] == `"` {
			i = skip_quoted_string(raw, i)
			continue
		}
		if raw[i] == `(` {
			i = skip_comment(raw, i)
			continue
		}
		if raw[i] == `;` {
			recipients << raw[start..i]
			start = i + 1
		}
		i++
	}
	recipients << raw[start..]
	return recipients
}

fn (mut c Client) send_data() ! {
	c.send_str('DATA\r\n')!
	c.expect_reply(.mail_start)!
}

fn (mut c Client) send_body(cfg Mail) ! {
	c.send_str(cfg.message_data())!
	c.expect_reply(.action_ok)!
}

fn (cfg &Mail) message_data() string {
	parts, attachments := cfg.mime_parts()

	message_body_len := cfg.body.len + cfg.text.body.len + cfg.html.body.len
	attachments_len := cfg.attachments.len + cfg.text.attachments.len + cfg.html.attachments.len
	mut sb := strings.new_builder(200 + message_body_len + attachments_len * 200)

	sb.write_string('From: ${format_addr(cfg.from)}\r\n')
	to := format_addr_list(cfg.to)
	if to != '' {
		sb.write_string('To: ${to}\r\n')
	}

	// Bcc addresses are not added here. They are delivered as envelope recipients.
	cc := format_addr_list(cfg.cc)
	if cc != '' {
		sb.write_string('Cc: ${cc}\r\n')
	}

	date := cfg.date.custom_format('ddd, D MMM YYYY HH:mm ZZ')
	sb.write_string('Date: ${date}\r\n')

	subject := if cfg.subject.is_ascii() && !cfg.subject.bytes().any(it < 32 || it == 127) {
		cfg.subject
	} else {
		encode_rfc2047(cfg.subject)
	}
	sb.write_string('Subject: ${subject}\r\n')
	sb.write_string('MIME-Version: 1.0\r\n')

	boundary := cfg.mime_boundary()
	if parts.len > 1 && attachments.len > 0 {
		alternative_boundary := '${boundary}-alternative'
		write_multipart_header(mut sb, 'multipart/mixed', boundary)
		write_multipart_boundary(mut sb, boundary)
		write_multipart_header(mut sb, 'multipart/alternative', alternative_boundary)
		for part in parts {
			write_multipart_boundary(mut sb, alternative_boundary)
			write_message_part(mut sb, part)
		}
		write_multipart_end(mut sb, alternative_boundary)
		write_attachments(mut sb, attachments, boundary)
	} else if parts.len > 1 {
		write_multipart_header(mut sb, 'multipart/alternative', boundary)
		for part in parts {
			write_multipart_boundary(mut sb, boundary)
			write_message_part(mut sb, part)
		}
		write_multipart_end(mut sb, boundary)
	} else if attachments.len > 0 {
		write_multipart_header(mut sb, 'multipart/mixed', boundary)
		write_multipart_boundary(mut sb, boundary)
		write_message_part(mut sb, parts[0])
		write_attachments(mut sb, attachments, boundary)
	} else {
		write_message_part(mut sb, parts[0])
	}
	sb.write_string('.\r\n')
	return sb.str()
}

// format_addr_list formats a mailbox-list for the To/Cc/Bcc headers.
// Input is separated by ';', output uses ',' per RFC 5322 #3.6.3.
//
//   'a@ex.com;b@ex.com'          ->  '<a@ex.com>, <b@ex.com>'
//   'User <a@ex.com>; b@ex.com'  ->  '"User" <a@ex.com>, <b@ex.com>'
//   'a@ex.com;;b@ex.com'         ->  '<a@ex.com>, <b@ex.com>'
//   '"Doe, John" <d@ex.com>'     ->  '"Doe, John" <d@ex.com>'
//   ''                           ->  ''
fn format_addr_list(raw string) string {
	if raw.trim_space() == '' {
		return ''
	}
	parts := split_recipient_list(raw)
	mut result := []string{}
	for part in parts {
		formatted := format_addr(part)
		if formatted != '' {
			result << formatted
		}
	}
	return result.join(', ')
}

// format_addr formats a single mailbox per RFC 5322 #3.4.
//
//   'User <u@ex.com>'  ->  '"User" <u@ex.com>'
//   'u@ex.com'         ->  '<u@ex.com>'
//   ''                 ->  ''
fn format_addr(addr string) string {
	trimmed := addr.trim_space()
	if trimmed == '' {
		return ''
	}

	display_name, addr_spec := split_mailbox(trimmed)
	name := display_name or {
		return '<${addr_spec}>'
	}
	unquoted_name := unquote_name(name)
	if unquoted_name != name {
		if !unquoted_name.is_ascii() {
			return '${encode_rfc2047(unquoted_name)} <${addr_spec}>'
		}
		return '${quote_name(unquoted_name)} <${addr_spec}>'
	}

	if encoded_phrase := format_rfc2047_phrase(name) {
		return '${encoded_phrase} <${addr_spec}>'
	}
	if !name.is_ascii() {
		return '${encode_rfc2047(name)} <${addr_spec}>'
	}

	return '${quote_name(name)} <${addr_spec}>'
}

// format_rfc2047_phrase preserves an RFC 5322 phrase containing at least one
// RFC 2047 encoded-word. Plain atoms and quoted-string words may be mixed into
// the phrase. Folding every word boundary keeps caller-supplied encoded
// sequences below the hard physical-line limit, just like encode_rfc2047's
// generated output.
fn format_rfc2047_phrase(s string) ?string {
	words := split_rfc5322_phrase_words(s) or { return none }
	if words.len == 0 {
		return none
	}
	mut has_encoded_word := false
	mut formatted := []Rfc2047PhraseWord{cap: words.len}
	for word in words {
		if !word.quoted && is_rfc2047_encoded_word(word.raw) {
			has_encoded_word = true
			formatted << Rfc2047PhraseWord{
				value:     word.raw
				semantic:  word.raw
				separated: word.separated
				encoded:   true
			}
			continue
		}
		if word.quoted {
			unquoted := unquote_name(word.raw)
			if unquoted == word.raw {
				return none
			}
			formatted << if unquoted.is_ascii() {
				Rfc2047PhraseWord{
					value:     word.raw
					semantic:  unquoted
					separated: word.separated
				}
			} else {
				Rfc2047PhraseWord{
					value:     encode_rfc2047(unquoted)
					semantic:  unquoted
					separated: word.separated
					encoded:   true
					generated: true
				}
			}
			continue
		}
		if !word.raw.is_ascii() {
			formatted << Rfc2047PhraseWord{
				value:     encode_rfc2047(word.raw)
				semantic:  word.raw
				separated: word.separated
				encoded:   true
				generated: true
			}
			continue
		}
		if !word.raw.bytes().all(is_rfc5322_atext(it)) {
			return none
		}
		formatted << Rfc2047PhraseWord{
			value:     word.raw
			semantic:  word.raw
			separated: word.separated
		}
	}
	if !has_encoded_word {
		return none
	}
	mut out := strings.new_builder(s.len + formatted.len * 3)
	for i, word in formatted {
		mut value := word.value
		if i > 0 {
			previous := formatted[i - 1]
			if word.separated {
				if previous.encoded && word.encoded && (previous.generated || word.generated) {
					if word.generated {
						// Whitespace between adjacent encoded-words is ignored by RFC 2047
						// decoders, so carry a newly introduced separator in the payload.
						value = encode_rfc2047(' ${word.semantic}')
					} else {
						out.write_string('\r\n =?utf-8?B?IA==?=')
					}
				}
				out.write_string('\r\n ')
			} else if previous.encoded && word.encoded {
				// Folding between adjacent encoded-words is semantically invisible.
				out.write_string('\r\n ')
			}
		}
		out.write_string(value)
	}
	return out.str()
}

struct Rfc5322PhraseWord {
	raw       string
	separated bool
	quoted    bool
}

struct Rfc2047PhraseWord {
	value     string
	semantic  string
	separated bool
	encoded   bool
	generated bool
}

fn split_rfc5322_phrase_words(s string) ?[]Rfc5322PhraseWord {
	mut words := []Rfc5322PhraseWord{}
	mut i := 0
	for i < s.len {
		mut separated := false
		for i < s.len && s[i] in [` `, `\t`, `\r`, `\n`] {
			separated = true
			i++
		}
		if i == s.len {
			break
		}
		start := i
		quoted := s[i] == `"`
		if quoted {
			i = skip_quoted_string(s, i)
			if i == s.len && s[i - 1] != `"` {
				return none
			}
		} else {
			for i < s.len && s[i] !in [` `, `\t`, `\r`, `\n`, `"`] {
				i++
			}
		}
		words << Rfc5322PhraseWord{
			raw:       s[start..i]
			separated: words.len > 0 && separated
			quoted:    quoted
		}
	}
	return words
}

// decode_rfc5322_quoted_phrase returns the semantic text of a valid plain
// phrase containing at least one quoted-string word. Atoms are preserved and
// quoted-pairs inside quoted strings are decoded by unquote_name.
fn decode_rfc5322_quoted_phrase(s string) ?string {
	words := split_rfc5322_phrase_words(s) or { return none }
	mut decoded := []string{cap: words.len}
	mut has_quoted_string := false
	for word in words {
		if !word.quoted && is_rfc2047_encoded_word(word.raw) {
			return none
		}
		if word.quoted {
			unquoted := unquote_name(word.raw)
			if unquoted == word.raw {
				return none
			}
			decoded << unquoted
			has_quoted_string = true
			continue
		}
		if !word.raw.bytes().all(it >= 0x80 || is_rfc5322_atext(it)) {
			return none
		}
		decoded << word.raw
	}
	if !has_quoted_string {
		return none
	}
	mut out := strings.new_builder(s.len)
	for i, word in words {
		if i > 0 && word.separated {
			out.write_u8(` `)
		}
		out.write_string(decoded[i])
	}
	return out.str()
}

fn is_rfc2047_encoded_word(word string) bool {
	if word.len < 8 || word.len > 75 || !word.starts_with('=?') || !word.ends_with('?=') {
		return false
	}
	parts := word[2..word.len - 2].split('?')
	return parts.len == 3 && parts[0] != '' && parts[2] != ''
		&& parts[1].to_upper() in ['B', 'Q']
}

fn is_rfc5322_atext(ch u8) bool {
	return ch.is_alnum() || ch in [`!`, `#`, `$`, `%`, `&`, `'`, `*`, `+`, `-`, `/`, `=`, `?`,
		`^`, `_`, `\``, `{`, `|`, `}`, `~`]
}

// encode_rfc2047 encodes s as one or more RFC 2047 encoded-words
// ('=?utf-8?B?<base64>?=') for use in a message header.
fn encode_rfc2047(s string) string {
	if s.len == 0 {
		return '=?utf-8?B??='
	}
	// The wrapper occupies 12 of the allowed 75 characters. Base64 output is a
	// multiple of four, so 45 input bytes produce the largest fitting payload
	// (60 characters). Move boundaries back over UTF-8 continuation bytes.
	max_chunk_bytes := 45
	mut words := []string{cap: s.len / max_chunk_bytes + 1}
	mut start := 0
	for start < s.len {
		mut end := if start + max_chunk_bytes < s.len { start + max_chunk_bytes } else { s.len }
		for end > start && end < s.len && s[end] & 0xc0 == 0x80 {
			end--
		}
		if end == start {
			// Invalid UTF-8 should still make progress; valid code points are at
			// most four bytes and cannot exhaust a 45-byte chunk.
			end = if start + max_chunk_bytes < s.len { start + max_chunk_bytes } else { s.len }
		}
		words << '=?utf-8?B?${base64.encode_str(s[start..end])}?='
		start = end
	}
	// Use a folded whitespace separator so arbitrarily many encoded-words never
	// create a physical header line over RFC 5322's 998-character hard limit.
	return words.join('\r\n ')
}

struct MimePart {
	body_type BodyType
	body      string
}

fn (cfg &Mail) mime_parts() ([]MimePart, []Attachment) {
	if cfg.text.body != '' || cfg.html.body != '' {
		mut parts := []MimePart{cap: 2}
		mut attachments := []Attachment{cap: cfg.attachments.len + cfg.text.attachments.len + cfg.html.attachments.len}
		if cfg.text.body != '' {
			parts << MimePart{
				body_type: .text
				body:      cfg.text.body
			}
		}
		attachments << cfg.attachments
		attachments << cfg.text.attachments
		if cfg.html.body != '' {
			parts << MimePart{
				body_type: .html
				body:      cfg.html.body
			}
		}
		attachments << cfg.html.attachments
		return parts, attachments
	}
	return [MimePart{
		body_type: cfg.body_type
		body:      cfg.body
	}], cfg.attachments
}

fn (cfg &Mail) mime_boundary() string {
	if cfg.boundary != '' {
		return cfg.boundary
	}
	return 'v-smtp-boundary'
}

fn write_multipart_header(mut sb strings.Builder, multipart_type string, boundary string) {
	sb.write_string('Content-Type: ${multipart_type}; boundary="${boundary}"\r\n\r\n')
}

fn write_multipart_boundary(mut sb strings.Builder, boundary string) {
	sb.write_string('--${boundary}\r\n')
}

fn write_multipart_end(mut sb strings.Builder, boundary string) {
	sb.write_string('--${boundary}--\r\n')
}

fn write_message_part(mut sb strings.Builder, part MimePart) {
	if part.body_type == .html {
		sb.write_string('Content-Type: text/html; charset=UTF-8\r\n')
	} else {
		sb.write_string('Content-Type: text/plain; charset=UTF-8\r\n')
	}
	sb.write_string('Content-Transfer-Encoding: base64\r\n\r\n')
	sb.write_string(fold_base64(base64.encode_str(part.body)))
	sb.write_string('\r\n')
}

fn write_attachments(mut sb strings.Builder, attachments []Attachment, boundary string) {
	for attachment in attachments {
		write_multipart_boundary(mut sb, boundary)
		sb.write_string(attachment.to_string())
		sb.write_string('\r\n')
	}
	write_multipart_end(mut sb, boundary)
}

fn (a &Attachment) to_string() string {
	crlf := '\r\n'
	// Filenames and content ids come from the caller (often a user-supplied
	// upload name) and are interpolated verbatim into the MIME headers below,
	// so strip CR and LF the same way strip_crlf() does for other header
	// values: otherwise they inject arbitrary headers or terminate DATA.
	name := strip_crlf(a.filename)
	filename := if name.is_ascii() {
		'filename=${quote_name(name)}'
	} else {
		// Header fields are ASCII, so other names use the form of RFC 2231.
		"filename*=UTF-8''" + urllib.query_escape(name).replace('+', '%20')
	}
	cid := if a.cid != '' {
		'Content-ID: <${strip_crlf(a.cid)}>${crlf}'
	} else {
		''
	}
	return 'Content-Type: application/octet-stream${crlf}${cid}Content-Transfer-Encoding: base64${crlf}Content-Disposition: attachment; ${filename}${crlf}${crlf}${fold_base64(base64.encode(a.bytes))}'
}

fn fold_base64(encoded string) string {
	if encoded.len <= 76 {
		return encoded
	}
	mut sb := strings.new_builder(encoded.len + encoded.len / 76 * 2)
	for start := 0; start < encoded.len; start += 76 {
		end := if start + 76 < encoded.len { start + 76 } else { encoded.len }
		sb.write_string(encoded[start..end])
		if end < encoded.len {
			sb.write_string('\r\n')
		}
	}
	return sb.str()
}
