module imap

import io
import net
import time
import encoding.base64

// These drive the client over a real socket against a scripted server, so that
// tagging, literal sending, continuations and the mailbox name encoding are
// checked as they behave on the wire.
const mock_greeting = '* OK [CAPABILITY IMAP4rev1 STARTTLS] mock ready'
const large_fetch_body = u8(`x`).repeat(300_000)

// run_server answers one session and reports every command it received on
// `seen`, so that a test can check what the client actually sent.
fn run_server(mut l net.TcpListener, hello string, seen chan string) {
	defer {
		seen.close()
	}
	mut c := l.accept() or { return }
	defer {
		c.close() or {}
	}
	// A client that fails mid-session may never say goodbye, so the read must
	// give up rather than leave the thread pinned for the rest of the suite.
	c.set_read_timeout(10 * time.second)
	c.write_string('${hello}\r\n') or { return }
	mut r := io.new_buffered_reader(reader: c)
	for {
		mut line := r.read_line() or { return }
		if line.contains('APPEND "BadTag"') {
			seen <- line
			c.write_string('a9999 OK wrong tag\r\n') or { return }
			r.read_line() or { return }
			return
		}
		if line.contains('APPEND "Reject"') {
			seen <- line
			tag := line.fields()[0]
			c.write_string('${tag} NO append refused\r\n') or { return }
			continue
		}
		// A command may carry literals. Each one is announced by the client,
		// acknowledged here, and only then sent.
		for {
			size := literal_size(line) or { break }
			c.write_string('+ go ahead\r\n') or { return }
			payload := read_exactly(mut r, size) or { return }
			rest := r.read_line() or { return }
			line = '${line}<${payload}>${rest}'
		}
		seen <- line
		fields := line.split(' ')
		if fields.len < 2 {
			continue
		}
		if fields[1].to_upper() == 'AUTHENTICATE' {
			c.write_string('+ continue\r\n') or { return }
			payload := r.read_line() or { return }
			seen <- payload
			c.write_string('${fields[0]} OK AUTHENTICATE completed\r\n') or { return }
			continue
		}
		c.write_string(mock_reply(fields[0], fields[1].to_upper(), line)) or { return }
		if fields[1].to_upper() == 'LOGOUT' {
			return
		}
	}
}

// literal_size reads the octet count a command line ends with, if any.
fn literal_size(line string) ?int {
	if !line.ends_with('}') {
		return none
	}
	start := line.last_index_u8(`{`)
	if start < 0 {
		return none
	}
	digits := line[start + 1..line.len - 1]
	if digits == '' {
		return none
	}
	for ch in digits {
		if ch < `0` || ch > `9` {
			return none
		}
	}
	return digits.int()
}

fn read_exactly(mut r io.BufferedReader, n int) !string {
	mut buf := []u8{len: n}
	mut got := 0
	for got < n {
		read := r.read(mut buf[got..])!
		if read <= 0 {
			return error('the client stopped short of the literal it announced')
		}
		got += read
	}
	return buf.bytestr()
}

// mock_reply renders the response to one command. The bodies are the examples
// printed in RFC 3501, with the numbers left as the RFC has them.
fn mock_reply(tag string, cmd string, line string) string {
	if cmd == 'CAPABILITY' {
		return '* CAPABILITY IMAP4rev1 STARTTLS AUTH=PLAIN UIDPLUS MOVE\r\n' + '${tag} OK CAPABILITY completed\r\n'
	}
	if cmd == 'LOGIN' {
		if line.contains('wrong') {
			return '${tag} NO [AUTHENTICATIONFAILED] Invalid credentials\r\n'
		}
		return '${tag} OK LOGIN completed\r\n'
	}
	if cmd == 'NOOP' {
		// A mailbox can change under a client at any moment, and this is how
		// the server says so: attached to whatever command is in flight.
		return '* 9 EXISTS\r\n* 2 RECENT\r\n${tag} OK NOOP completed\r\n'
	}
	if cmd == 'WRONGTAG' {
		return 'a9999 OK wrong tag\r\n'
	}
	if cmd == 'ORDERED' {
		return '* 11 EXISTS\r\n* 5 EXPUNGE\r\n${tag} OK updates completed\r\n'
	}
	if cmd == 'FAILUPDATE' {
		return '* 12 EXISTS\r\n${tag} NO command refused\r\n'
	}
	if cmd == 'LIST' || cmd == 'LSUB' {
		return '* ${cmd} (\\Noselect) "/" ""\r\n' + '* ${cmd} (\\HasNoChildren) "/" INBOX\r\n' + '* ${cmd} (\\HasChildren) "/" "Travail"\r\n' + '* ${cmd} () "/" "Travail/&AMk-t&AOk- 2026"\r\n' + '${tag} OK ${cmd} completed\r\n'
	}
	if cmd == 'SELECT' || cmd == 'EXAMINE' {
		if line.contains('Nope') {
			return '${tag} NO Mailbox does not exist\r\n'
		}
		mode := if cmd == 'SELECT' { 'READ-WRITE' } else { 'READ-ONLY' }
		return '* 172 EXISTS\r\n* 1 RECENT\r\n' + '* OK [UNSEEN 12] Message 12 is first unseen\r\n' + '* OK [UIDVALIDITY 3857529045] UIDs valid\r\n' + '* OK [UIDNEXT 4392] Predicted next UID\r\n' + '* FLAGS (\\Answered \\Flagged \\Deleted \\Seen \\Draft)\r\n' + '* OK [PERMANENTFLAGS (\\Deleted \\Seen \\*)] Limited\r\n' + '${tag} OK [${mode}] ${cmd} completed\r\n'
	}
	if cmd == 'STATUS' {
		return '* STATUS "Travail/&AMk-t&AOk- 2026" (MESSAGES 231 UIDNEXT 44292 UNSEEN 3)\r\n' + '${tag} OK STATUS completed\r\n'
	}
	if cmd == 'SEARCH' {
		return '* SEARCH 1 2 3 4 5 9 84 882\r\n${tag} OK SEARCH completed\r\n'
	}
	if cmd == 'FETCH' {
		if line.contains('BIG') {
			return big_fetch_reply(tag)
		}
		return fetch_reply(tag)
	}
	if cmd == 'UID' {
		if line.contains(' SEARCH ') {
			return '* SEARCH 4827313 4827943\r\n${tag} OK UID SEARCH completed\r\n'
		}
		if line.contains(' FETCH ') {
			return fetch_reply(tag)
		}
		return '${tag} OK UID completed\r\n'
	}
	if cmd == 'STORE' {
		return '* 2 FETCH (FLAGS (\\Seen \\Deleted))\r\n${tag} OK STORE completed\r\n'
	}
	if cmd == 'EXPUNGE' {
		return '* 3 EXPUNGE\r\n* 3 EXPUNGE\r\n* 5 EXPUNGE\r\n* 8 EXISTS\r\n' + '${tag} OK EXPUNGE completed\r\n'
	}
	if cmd == 'CLOSE' {
		// Dovecot reports the removals and sends no fresh count behind them,
		// which is what a client has to cope with.
		return '* 1 EXPUNGE\r\n* 1 EXPUNGE\r\n${tag} OK CLOSE completed\r\n'
	}
	if cmd == 'APPEND' {
		return '${tag} OK [APPENDUID 3857529045 45] APPEND completed\r\n'
	}
	if cmd == 'LOGOUT' {
		return '* BYE mock signing off\r\n${tag} OK LOGOUT completed\r\n'
	}
	if cmd == 'BYE' {
		return '* BYE server going away\r\n'
	}
	if cmd in ['CREATE', 'DELETE', 'RENAME', 'CHECK', 'SUBSCRIBE', 'UNSUBSCRIBE', 'UNSELECT', 'COPY',
		'MOVE'] {
		return '${tag} OK ${cmd} completed\r\n'
	}
	return '${tag} BAD unknown command\r\n'
}

// fetch_reply returns two messages, the first carrying a literal whose payload
// deliberately reads like protocol.
fn fetch_reply(tag string) string {
	body := 'Subject: UID 999 FLAGS (\\Deleted)\r\n\r\nnot protocol\r\n'
	return '* 2 FETCH (UID 4827313 RFC822.SIZE 44827 FLAGS (\\Seen) BODY[] {${body.len}}\r\n' + '${body})\r\n' + '* 84 FETCH (UID 4827943 FLAGS (\\Answered))\r\n' + '${tag} OK FETCH completed\r\n'
}

// big_fetch_reply returns one message whose literal runs well past the size of
// a single read from the connection.
fn big_fetch_reply(tag string) string {
	body := large_fetch_body
	return '* 1 FETCH (UID 1 BODY[] {${body.len}}\r\n${body})\r\n${tag} OK FETCH completed\r\n'
}

// drain collects everything the server reported, once it has closed the
// channel at the end of the session.
fn drain(seen chan string) []string {
	mut out := []string{}
	for {
		line := <-seen or { break }
		out << line
	}
	return out
}

// start starts a server and returns the port it is listening on.
fn start(mut l net.TcpListener, hello string, seen chan string) !(int, thread) {
	port := l.addr()!.port()!
	return port, spawn run_server(mut l, hello, seen)
}

fn test_a_full_session() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'bob'
		password:            'hunter2'
		allow_insecure_auth: true
	)!
	assert c.is_open
	assert !c.encrypted

	assert c.capability()! == ['IMAP4rev1', 'STARTTLS', 'AUTH=PLAIN', 'UIDPLUS', 'MOVE']
	assert c.supports('move')!
	assert !c.supports('IDLE')!

	boxes := c.list_mailboxes('', '*')!
	assert boxes.len == 4
	assert boxes[0].name == ''
	assert boxes[1].name == 'INBOX'
	assert boxes[1].delimiter == '/'
	// The name comes back as UTF-8, not as the modified UTF-7 it travelled in.
	assert boxes[3].name == 'Travail/Été 2026'

	inbox := c.select_mailbox('INBOX')!
	assert inbox.exists == 172
	assert inbox.recent == 1
	assert inbox.unseen == 12
	assert inbox.uid_validity == 3857529045
	assert inbox.uid_next == 4392
	assert inbox.permanent_flags == ['\\Deleted', '\\Seen', '\\*']
	assert !inbox.read_only
	assert c.selected == 'INBOX'
	assert c.exists == 172

	found := c.search('UNSEEN')!
	// The consecutive numbers come back as a range, which is what will be sent
	// to the server next.
	assert found.str() == '1:5,9,84,882'

	msgs := c.fetch(found, 'BODY.PEEK[]')!
	assert msgs.len == 2
	assert msgs[0].uid == 4827313
	assert msgs[0].size == 44827
	assert msgs[0].flags == ['\\Seen']
	assert msgs[0].body().ends_with('not protocol\r\n')
	assert msgs[1].uid == 4827943
	assert msgs[1].body() == ''

	assert c.uid_search('UNSEEN')!.str() == '4827313,4827943'

	c.mark_seen(seq_set([u32(2)]))!
	assert c.expunge()! == [u32(3), 3, 5]
	assert c.exists == 8

	c.close_mailbox()!
	assert c.selected == ''
	c.close()!
	assert !c.is_open
	th.wait()
	l.close() or {}

	sent := drain(seen)
	assert sent == [
		'a0001 LOGIN "bob" "hunter2"',
		'a0002 CAPABILITY',
		'a0003 CAPABILITY',
		'a0004 CAPABILITY',
		'a0005 LIST "" "*"',
		'a0006 SELECT "INBOX"',
		'a0007 SEARCH UNSEEN',
		'a0008 FETCH 1:5,9,84,882 BODY.PEEK[]',
		'a0009 UID SEARCH UNSEEN',
		'a0010 STORE 2 +FLAGS.SILENT (\\Seen)',
		'a0011 EXPUNGE',
		'a0012 CLOSE',
		'a0013 LOGOUT',
	]
}

fn test_mailbox_names_travel_encoded() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	c.create_mailbox('Travail/Été 2026')!
	c.rename_mailbox('Travail/Été 2026', 'Archive/受信')!
	c.subscribe('Archive/受信')!
	c.delete_mailbox('Archive/受信')!
	status := c.status('Travail/Été 2026', ['MESSAGES', 'UIDNEXT', 'UNSEEN'])!
	assert status.name == 'Travail/Été 2026'
	assert status.messages == 231
	assert status.uid_next == 44292
	c.close()!
	th.wait()
	l.close() or {}

	sent := drain(seen)
	assert sent == [
		'a0001 CREATE "Travail/&AMk-t&AOk- 2026"',
		'a0002 RENAME "Travail/&AMk-t&AOk- 2026" "Archive/&U9dP4Q-"',
		'a0003 SUBSCRIBE "Archive/&U9dP4Q-"',
		'a0004 DELETE "Archive/&U9dP4Q-"',
		'a0005 STATUS "Travail/&AMk-t&AOk- 2026" (MESSAGES UIDNEXT UNSEEN)',
		'a0006 LOGOUT',
	]
}

fn append_body(text string) []u8 {
	// APPEND reads these static literals without modifying them.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_append_sends_the_message_as_a_literal() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	body := 'Subject: hi\r\n\r\nThe body, with a } and a { in it.\r\n'
	c.append('Sent', ['\\Seen'], time.unix(1739577600), append_body(body))!
	// A message with no flags and no date is the common case.
	c.append('Sent', [], time.Time{}, append_body('x'))!
	c.close()!
	th.wait()
	l.close() or {}

	sent := drain(seen)
	// The literal is reported by the mock inside angle brackets, so the whole
	// command including the payload is visible here.
	assert sent[0] == 'a0001 APPEND "Sent" (\\Seen) "15-Feb-2025 00:00:00 +0000" {${body.len}}<${body}>'
	assert sent[1] == 'a0002 APPEND "Sent" {1}<x>'
	assert sent[2] == 'a0003 LOGOUT'
}

fn test_a_password_a_quoted_string_cannot_hold_becomes_a_literal() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	// A password with an accent is eight bit, which a quoted string is not
	// defined over.
	mut c := new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'bob'
		password:            'mot-de-passé'
		allow_insecure_auth: true
	)!
	c.close()!
	th.wait()
	l.close() or {}

	sent := drain(seen)
	assert sent[0] == 'a0001 LOGIN "bob" {13}<mot-de-passé>'
}

fn test_examine_reports_the_mailbox_as_read_only() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	box := c.examine_mailbox('INBOX')!
	assert box.read_only
	assert box.exists == 172
	c.close()!
	th.wait()
	l.close() or {}

	// No username was configured, so no LOGIN should have gone out.
	assert drain(seen)[0] == 'a0001 EXAMINE "INBOX"'
}

fn test_unsolicited_updates_reach_the_client() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	c.select_mailbox('INBOX')!
	assert c.exists == 172
	// The NOOP reply carries an EXISTS that has nothing to do with the NOOP:
	// mail arrived while the session was doing something else.
	c.noop()!
	assert c.exists == 9
	assert c.recent == 2
	// Leaving the mailbox clears counters that no longer describe a selected
	// mailbox, even when Dovecot reports removals without a fresh count.
	c.close_mailbox()!
	assert c.exists == 0
	c.close()!
	th.wait()
	l.close() or {}
	drain(seen)
}

fn test_an_explicit_count_wins_over_the_arithmetic() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	c.select_mailbox('INBOX')!
	// Three removals and an EXISTS of 8. The server's own number is the one
	// to trust, not 172 minus three.
	c.expunge()!
	assert c.exists == 8
	c.close()!
	th.wait()
	l.close() or {}
	drain(seen)
}

fn test_unsolicited_counts_and_removals_keep_arrival_order() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!
	c.select_mailbox('INBOX')!

	c.command('ORDERED')!
	assert c.exists == 10
	c.close()!
	th.wait()
	l.close() or {}
	drain(seen)
}

fn test_unsolicited_updates_survive_a_refused_command() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!
	c.select_mailbox('INBOX')!

	c.command('FAILUPDATE') or {
		assert err.msg().contains('command refused')
		assert c.exists == 12
		c.noop()!
		c.close()!
		th.wait()
		l.close() or {}
		drain(seen)
		return
	}
	assert false, 'the command must remain refused after applying its updates'
}

fn test_a_refused_login_is_an_error() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	// Driven by hand rather than through new_client, so that the connection is
	// still in reach once the login is refused.
	mut c := Client{
		Config: Config{
			server:              '127.0.0.1'
			port:                port
			username:            'bob'
			password:            'wrong'
			allow_insecure_auth: true
		}
	}
	c.connect()!
	c.login() or {
		assert err.msg().contains('Invalid credentials')
		c.close()!
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 LOGIN "bob" "wrong"', 'a0002 LOGOUT']
		return
	}
	assert false, 'a NO completion must not be reported as success'
}

fn test_a_refused_command_leaves_the_session_usable() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	c.select_mailbox('INBOX')!
	assert c.selected == 'INBOX'
	assert c.exists == 172
	c.select_mailbox('Nope') or {
		assert err.msg().contains('Mailbox does not exist')
		assert c.selected == ''
		assert c.exists == 0
		assert c.recent == 0
		// The failure was the server's answer, not a broken connection, so the
		// next command must still work.
		c.noop()!
		c.close()!
		th.wait()
		l.close() or {}
		drain(seen)
		return
	}
	assert false, 'selecting a missing mailbox must fail'
}

fn test_an_unknown_command_reports_bad() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	c.command('XYZZY') or {
		assert err.msg().contains('unknown command')
		c.close()!
		th.wait()
		l.close() or {}
		drain(seen)
		return
	}
	assert false, 'a BAD completion must not be reported as success'
}

fn test_a_bye_greeting_is_refused() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, '* BYE too many connections', seen)!

	mut c := Client{
		Config: Config{
			server: '127.0.0.1'
			port:   port
		}
	}
	c.connect() or {
		assert err.msg().contains('refused the connection')
		assert !c.is_open
		l.close() or {}
		th.wait()
		return
	}
	assert false, 'a BYE greeting must not open a session'
}

fn test_a_preauth_greeting_opens_the_session() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, '* PREAUTH IMAP4rev1 already authenticated', seen)!

	mut c := new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'already'
		password:            'unused'
		allow_insecure_auth: true
	)!
	assert c.is_open
	c.noop()!
	c.close()!
	th.wait()
	l.close() or {}
	assert drain(seen) == ['a0001 NOOP', 'a0002 LOGOUT']
}

fn test_greeting_logindisabled_prevents_sending_credentials() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, '* OK [CAPABILITY IMAP4rev1 LOGINDISABLED] no cleartext login', seen)!

	new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'bob'
		password:            'secret'
		allow_insecure_auth: true
	) or {
		assert err.msg().contains('disabled LOGIN')
		th.wait()
		l.close() or {}
		assert drain(seen) == []
		return
	}
	assert false, 'LOGINDISABLED must prevent automatic LOGIN'
}

fn test_preauth_cannot_bypass_requested_starttls() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, '* PREAUTH already authenticated', seen)!

	new_client(server: '127.0.0.1', port: port, starttls: true, validate: false) or {
		assert err.msg().contains('before STARTTLS')
		th.wait()
		l.close() or {}
		assert drain(seen) == []
		return
	}
	assert false, 'PREAUTH cannot satisfy a requested STARTTLS upgrade'
}

fn test_a_refused_starttls_closes_the_transport() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	new_client(server: '127.0.0.1', port: port, starttls: true, validate: false) or {
		assert err.msg().contains('unknown command')
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 STARTTLS']
		return
	}
	assert false, 'a refused STARTTLS must fail construction'
}

fn test_a_failed_automatic_login_closes_the_transport() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'bob'
		password:            'wrong'
		allow_insecure_auth: true
	) or {
		assert err.msg().contains('Invalid credentials')
		// The mock exits only after its peer closes, so this also verifies that
		// the setup error did not leave the transport behind.
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 LOGIN "bob" "wrong"']
		return
	}
	assert false, 'a refused automatic login must fail construction'
}

fn test_connect_rejects_replacing_a_live_transport() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!
	c.connect() or {
		assert err.msg().contains('already connected')
		c.noop()!
		c.close()!
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 NOOP', 'a0002 LOGOUT']
		return
	}
	assert false, 'connect must not replace an open transport'
}

fn test_a_wrong_completion_tag_closes_the_transport() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!
	c.command('WRONGTAG') or {
		assert err.msg().contains('a9999')
		assert !c.transport_open
		assert !c.is_open
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 WRONGTAG']
		return
	}
	assert false, 'a mismatched completion tag must invalidate the session'
}

fn test_a_wrong_literal_continuation_tag_closes_the_transport() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!
	c.append('BadTag', [], time.Time{}, append_body('body')) or {
		assert err.msg().contains('a9999')
		assert !c.transport_open
		assert !c.is_open
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 APPEND "BadTag" {4}']
		return
	}
	assert false, 'a mismatched continuation tag must invalidate the session'
}

fn test_a_refused_literal_continuation_keeps_the_session_usable() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!
	c.append('Reject', [], time.Time{}, append_body('body')) or {
		assert err.msg().contains('append refused')
		assert c.transport_open
		assert c.is_open
		c.noop()!
		c.close()!
		th.wait()
		l.close() or {}
		assert drain(seen) == [
			'a0001 APPEND "Reject" {4}',
			'a0002 NOOP',
			'a0003 LOGOUT',
		]
		return
	}
	assert false, 'a refused continuation must be reported as an error'
}

fn test_sasl_plain_can_be_selected_during_construction() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, '* OK [CAPABILITY IMAP4rev1 AUTH=PLAIN LOGINDISABLED] ready', seen)!
	mut c := new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'bob'
		password:            'hunter2'
		auth_method:         .plain
		allow_insecure_auth: true
	)!
	c.close()!
	th.wait()
	l.close() or {}
	assert drain(seen) == [
		'a0001 AUTHENTICATE PLAIN',
		base64.encode_str('\x00bob\x00hunter2'),
		'a0002 LOGOUT',
	]
}

fn test_sasl_plain_rejects_a_nul_in_the_credentials_before_sending_anything() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, '* OK [CAPABILITY IMAP4rev1 AUTH=PLAIN] ready', seen)!
	new_client(
		server:              '127.0.0.1'
		port:                port
		username:            'bob'
		password:            'hunter\x002'
		auth_method:         .plain
		allow_insecure_auth: true
	) or {
		assert err.msg().contains('NUL')
		th.wait()
		l.close() or {}
		assert drain(seen) == []
		return
	}
	assert false, 'a NUL byte in the password must be refused'
}

fn test_authentication_debug_lines_are_redacted() {
	login := imap_debug_line('a0001 LOGIN "bob" "hunter2"', true)
	assert login == 'a0001 LOGIN <credentials redacted>'
	assert !login.contains('bob')
	assert !login.contains('hunter2')
	plain := imap_debug_line(base64.encode_str('\x00bob\x00hunter2'), true)
	assert plain == '<authentication data redacted>'
	assert imap_debug_line('a0002 NOOP', false) == 'a0002 NOOP'
}

fn test_an_unsolicited_bye_closes_the_local_transport() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!
	mut c := new_client(server: '127.0.0.1', port: port)!

	c.command('BYE') or {
		assert err.msg().contains('server closed the session')
		assert !c.is_open
		assert !c.transport_open
		th.wait()
		l.close() or {}
		assert drain(seen) == ['a0001 BYE']
		return
	}
	assert false, 'an unsolicited BYE must fail the outstanding command'
}

fn test_ssl_and_starttls_are_mutually_exclusive() {
	new_client(server: 'imap.example.com', ssl: true, starttls: true) or {
		assert err.msg().contains('cannot use both')
		return
	}
	assert false, 'asking for both TLS modes must be rejected'
}

fn test_tls_certificate_validation_defaults_to_on() {
	config := Config{}
	assert config.validate
	assert !Config{
		validate: false
	}.validate
}

fn test_plaintext_credentials_require_explicit_opt_in() {
	new_client(server: '127.0.0.1', port: 1, username: 'bob', password: 'secret') or {
		assert err.msg().contains('allow_insecure_auth')
		return
	}
	assert false, 'plaintext credentials must be rejected before dialing'
}

fn test_tls_validation_requires_an_explicit_ca_bundle() {
	new_client(server: 'imap.example.com', ssl: true) or {
		assert err.msg().contains('requires a CA bundle')
		return
	}
	assert false, 'validated TLS without trust roots must fail before dialing'
}

fn test_bracketed_ipv6_is_normalized_for_tls_identity_checks() {
	assert normalize_tls_hostname('[2001:db8::1]') == '2001:db8::1'
	assert normalize_tls_hostname('2001:db8::1') == '2001:db8::1'
	assert normalize_tls_hostname('imap.example.com') == 'imap.example.com'
}

fn test_empty_sets_do_not_reach_the_server() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	empty := SeqSet{}
	assert c.fetch(empty, 'BODY.PEEK[]')!.len == 0
	assert c.uid_fetch(empty, 'BODY.PEEK[]')!.len == 0
	assert c.store(empty, '+FLAGS', ['\\Seen'])!.len == 0
	c.copy(empty, 'Archive')!
	c.move(empty, 'Archive')!
	c.close()!
	th.wait()
	l.close() or {}

	// An empty sequence set is not valid syntax, so nothing may be sent.
	assert drain(seen) == ['a0001 LOGOUT']
}

fn test_a_literal_larger_than_one_read_comes_back_whole() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	// The decoder reads the connection a chunk at a time, so a literal has to
	// be stitched across chunk boundaries. This one spans many of them, and
	// the syntax after it still has to be found.
	msgs := c.fetch(seq_set([u32(1)]), 'BODY.PEEK[BIG]')!
	assert msgs.len == 1
	assert msgs[0].uid == 1
	assert msgs[0].body().len == 300000
	assert msgs[0].body() == large_fetch_body
	c.close()!
	th.wait()
	l.close() or {}
	drain(seen)
}

fn test_close_is_idempotent() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	seen := chan string{cap: 64}
	port, th := start(mut l, mock_greeting, seen)!

	mut c := new_client(server: '127.0.0.1', port: port)!
	c.close()!
	c.close()!
	th.wait()
	l.close() or {}
	assert drain(seen) == ['a0001 LOGOUT']
}

fn test_default_ports() {
	plain := Client{
		Config: Config{}
	}
	assert plain.effective_port() == default_port
	implicit := Client{
		Config: Config{
			ssl: true
		}
	}
	assert implicit.effective_port() == default_ssl_port
	explicit := Client{
		Config: Config{
			ssl:  true
			port: 1143
		}
	}
	assert explicit.effective_port() == 1143
}

fn test_build_args_splits_out_what_must_be_a_literal() {
	text, literals := build_args('LOGIN', ['bob', 'plain'])
	assert text == ['LOGIN "bob" "plain"']
	assert literals == [][]u8{}

	// A newline cannot travel in a quoted string, which may not span lines.
	multi, payloads := build_args('LOGIN', ['bob', 'two\r\nlines'])
	assert multi == ['LOGIN "bob" ', '']
	assert payloads.len == 1
	assert payloads[0].bytestr() == 'two\r\nlines'

	// Quotes and backslashes are escaped rather than promoted to a literal.
	escaped, none_needed := build_args('CREATE', ['od"d\\name'])
	assert escaped == ['CREATE "od\\"d\\\\name"']
	assert none_needed.len == 0
}

fn test_append_dates_are_rendered_as_utc() {
	local := time.Time{
		year:     2026
		month:    9
		day:      7
		hour:     12
		minute:   34
		second:   56
		is_local: true
	}
	utc := local.local_to_utc()
	expected := '${utc.day:02}-${month_names[utc.month - 1]}-${utc.year:04} ${utc.hour:02}:${utc.minute:02}:${utc.second:02} +0000'
	assert format_internal_date(local) == expected
}

// The transcripts below are the examples printed in RFC 3501, so that the
// grammar is checked against what the specification says a server sends rather
// than against what this implementation happens to produce.

// client_over drives the response reader off a fixed buffer, which is the
// whole session apart from the socket.
fn client_over(s string) &Client {
	return &Client{
		dec:     decoder_over(s)
		is_open: true
	}
}

fn test_decoder_reads_the_four_shapes_of_the_grammar() {
	mut d := decoder_over('ATOM "a quoted \\"string\\"" {5}\r\nab\r\ncd (a (b c) NIL)')
	assert d.atom()! == 'ATOM'
	d.sp()!
	assert d.quoted()! == 'a quoted "string"'
	d.sp()!
	// A literal is defined by its length, so the line ending inside it is
	// content and the one after it is not.
	assert d.literal()! == 'ab\r\nc'
	assert d.atom()! == 'd'
	d.sp()!
	// A nested list is stepped over whole, whatever it holds.
	d.skip_value()!
	assert d.pos == d.filled
}

fn test_a_quoted_string_never_ends_early() {
	mut d := decoder_over('"a\\\\b" "c\\"d" ""')
	assert d.quoted()! == 'a\\b'
	d.sp()!
	assert d.quoted()! == 'c"d'
	d.sp()!
	assert d.quoted()! == ''
}

fn test_atoms_stop_at_the_specials() {
	// Each of these characters ends an atom, which is what stops one from
	// swallowing the syntax around it.
	for special in ['(', ')', '{', ' ', '%', '*', '"', '\\', ']'] {
		mut d := decoder_over('WORD${special}rest')
		assert d.atom()! == 'WORD', '`${special}` did not end the atom'
	}
}

fn test_a_number_that_overflows_is_refused() {
	mut d := decoder_over('4294967296')
	d.number() or { return }
	assert false, 'a number past 32 bits must not be accepted'
}

fn test_select_reports_the_mailbox_state() {
	// RFC 3501 section 6.3.1.
	mut c := client_over('* 172 EXISTS\r\n' + '* 1 RECENT\r\n' + '* OK [UNSEEN 12] Message 12 is first unseen\r\n' + '* OK [UIDVALIDITY 3857529045] UIDs valid\r\n' + '* OK [UIDNEXT 4392] Predicted next UID\r\n' + '* FLAGS (\\Answered \\Flagged \\Deleted \\Seen \\Draft)\r\n' + '* OK [PERMANENTFLAGS (\\Deleted \\Seen \\*)] Limited\r\n' + 'a0001 OK [READ-WRITE] SELECT completed\r\n')
	res := c.read_response('a0001')!
	assert res.exists == 172
	assert res.recent == 1
	assert res.unseen == 12
	assert res.uid_validity == 3857529045
	assert res.uid_next == 4392
	assert res.flags == ['\\Answered', '\\Flagged', '\\Deleted', '\\Seen', '\\Draft']
	assert res.permanent_flags == ['\\Deleted', '\\Seen', '\\*']
	assert !res.read_only
	assert res.code == 'READ-WRITE'
}

fn test_uid_validity_holds_the_full_32_bit_range() {
	mut c := client_over('* OK [UIDVALIDITY 4294967295] UIDs valid\r\na1 OK done\r\n')
	assert c.read_response('a1')!.uid_validity == 4294967295
}

fn test_list_reads_every_form_of_a_mailbox_name() {
	mut c := client_over('* LIST (\\Noselect) "/" ""\r\n' + '* LIST () "." INBOX\r\n' + '* LIST (\\HasChildren \\Marked) "/" "Work/Reports 2026"\r\n' + '* LIST (\\Noinferiors) NIL "Flat"\r\n' + '* LIST () "/" "od\\"d"\r\n' + '* LIST () "/" {7}\r\nliteral\r\n' + '* LIST () "/" "&AMk-l&AOk-ments"\r\n' + '* LIST (\\HasChildren) "/" "foo" (CHILDINFO ("SUBSCRIBED"))\r\n' + 'a1 OK LIST completed\r\n')
	boxes := c.read_response('a1')!.mailboxes
	assert boxes.len == 8
	// The empty name is how a client discovers the delimiter, so it survives.
	assert boxes[0].name == ''
	assert boxes[0].delimiter == '/'
	assert boxes[0].attributes == ['\\Noselect']
	// A bare atom is a valid mailbox name.
	assert boxes[1].name == 'INBOX'
	assert boxes[1].delimiter == '.'
	assert boxes[2].name == 'Work/Reports 2026'
	assert boxes[2].attributes == ['\\HasChildren', '\\Marked']
	// NIL means a flat namespace.
	assert boxes[3].delimiter == ''
	// An escaped quote does not end the name.
	assert boxes[4].name == 'od"d'
	// A name may arrive as a literal.
	assert boxes[5].name == 'literal'
	// And it comes back as UTF-8, not as the modified UTF-7 it travelled in.
	assert boxes[6].name == 'Éléments'
	// LIST-EXTENDED data after the name is consumed even though it is not
	// represented in MailboxInfo.
	assert boxes[7].name == 'foo'
}

fn test_fetch_reads_metadata() {
	mut c := client_over('* 23 FETCH (FLAGS (\\Seen) UID 4827313 RFC822.SIZE 44827)\r\n' + '* 24 FETCH (UID 4827943 FLAGS (\\Seen \\Answered))\r\n' + 'a1 OK FETCH completed\r\n')
	msgs := c.read_response('a1')!.messages
	assert msgs.len == 2
	assert msgs[0].seq == 23
	assert msgs[0].uid == 4827313
	assert msgs[0].size == 44827
	assert msgs[0].flags == ['\\Seen']
	// Items may come in any order.
	assert msgs[1].seq == 24
	assert msgs[1].uid == 4827943
	assert msgs[1].flags == ['\\Seen', '\\Answered']
}

fn test_message_content_is_never_read_as_protocol() {
	// The reason this module tokenises rather than searching the line: a
	// message whose subject says `UID 999` answers a search for `UID ` just as
	// readily as the real field does.
	body := 'Subject: UID 999 FLAGS (\\Deleted)\r\n\r\nRFC822.SIZE 1\r\n'
	mut c := client_over('* 5 FETCH (UID 7 RFC822.SIZE 42 BODY[] {${body.len}}\r\n' + '${body})\r\n' + 'a1 OK FETCH completed\r\n')
	msgs := c.read_response('a1')!.messages
	assert msgs.len == 1
	assert msgs[0].uid == 7
	assert msgs[0].size == 42
	assert msgs[0].flags == []
	assert msgs[0].body() == body
}

fn test_an_envelope_subject_cannot_forge_a_field() {
	// The same trap, in a quoted string rather than a literal.
	mut c := client_over('* 1 FETCH (ENVELOPE (NIL "UID 999 RFC822.SIZE 5" NIL NIL NIL NIL NIL NIL NIL NIL) UID 3)\r\n' + 'a1 OK done\r\n')
	msgs := c.read_response('a1')!.messages
	assert msgs[0].uid == 3
	assert msgs[0].size == 0
	envelope := msgs[0].envelope or {
		assert false, 'the envelope was not parsed'
		return
	}
	assert envelope.subject == 'UID 999 RFC822.SIZE 5'
}

fn test_envelope_from_the_rfc_example() {
	// RFC 3501 section 7.4.2.
	mut c := client_over('* 12 FETCH (ENVELOPE ' + '("Wed, 17 Jul 1996 02:23:25 -0700 (PDT)" ' + '"IMAP4rev1 WG mtg summary and minutes" ' + '(("Terry Gray" NIL "gray" "cac.washington.edu")) ' + '(("Terry Gray" NIL "gray" "cac.washington.edu")) ' + '(("Terry Gray" NIL "gray" "cac.washington.edu")) ' + '((NIL NIL "imap" "cac.washington.edu")) ' + '((NIL NIL "minutes" "CNRI.Reston.VA.US")' + '("John Klensin" NIL "KLENSIN" "MIT.EDU")) ' + 'NIL NIL "<B27397-0100000@cac.washington.edu>"))\r\n' + 'a1 OK done\r\n')
	msgs := c.read_response('a1')!.messages
	envelope := msgs[0].envelope or {
		assert false, 'the envelope was not parsed'
		return
	}
	assert envelope.date == 'Wed, 17 Jul 1996 02:23:25 -0700 (PDT)'
	assert envelope.subject == 'IMAP4rev1 WG mtg summary and minutes'
	assert envelope.from.len == 1
	assert envelope.from[0].name == 'Terry Gray'
	assert envelope.from[0].addr() == 'gray@cac.washington.edu'
	assert envelope.to.len == 1
	assert envelope.to[0].name == ''
	assert envelope.to[0].addr() == 'imap@cac.washington.edu'
	assert envelope.cc.len == 2
	assert envelope.cc[1].addr() == 'KLENSIN@MIT.EDU'
	// NIL for a header the message did not carry.
	assert envelope.bcc == []
	assert envelope.in_reply_to == ''
	assert envelope.message_id == '<B27397-0100000@cac.washington.edu>'
}

fn test_a_single_part_body_structure() {
	// RFC 3501 section 6.4.5.
	mut c := client_over('* 5 FETCH (BODY ("TEXT" "PLAIN" ("CHARSET" "US-ASCII") NIL NIL "7BIT" 3028 92))\r\n' + 'a1 OK done\r\n')
	structure := c.read_response('a1')!.messages[0].structure or {
		assert false, 'the body structure was not parsed'
		return
	}
	assert structure.mime_type() == 'text/plain'
	assert structure.params['charset'] == 'US-ASCII'
	assert structure.encoding == '7BIT'
	assert structure.size == 3028
	assert structure.lines == 92
	assert structure.parts == []
}

fn test_a_nested_multipart_body_structure() {
	mut c := client_over('* 6 FETCH (BODYSTRUCTURE (' + '(("TEXT" "PLAIN" ("CHARSET" "US-ASCII") NIL NIL "7BIT" 1152 23)' + '("TEXT" "HTML" ("CHARSET" "US-ASCII") NIL NIL "QUOTED-PRINTABLE" 1024 15)' + ' "ALTERNATIVE" ("BOUNDARY" "inner") NIL NIL)' + '("IMAGE" "GIF" ("NAME" "cat.gif") "<id@x>" "a cat" "BASE64" 4554)' + ' "MIXED" ("BOUNDARY" "outer") NIL NIL))\r\n' + 'a1 OK done\r\n')
	structure := c.read_response('a1')!.messages[0].structure or {
		assert false, 'the body structure was not parsed'
		return
	}
	assert structure.mime_type() == 'multipart/mixed'
	assert structure.parts.len == 2
	alternative := structure.parts[0]
	assert alternative.mime_type() == 'multipart/alternative'
	assert alternative.params['boundary'] == 'inner'
	assert alternative.parts.len == 2
	assert alternative.parts[0].mime_type() == 'text/plain'
	assert alternative.parts[1].mime_type() == 'text/html'
	assert alternative.parts[1].encoding == 'QUOTED-PRINTABLE'
	image := structure.parts[1]
	assert image.mime_type() == 'image/gif'
	assert image.params['name'] == 'cat.gif'
	assert image.id == '<id@x>'
	assert image.description == 'a cat'
	assert image.size == 4554
	assert structure.params['boundary'] == 'outer'
}

fn test_an_rfc822_part_retains_the_attached_message_structure() {
	mut c := client_over('* 7 FETCH (BODYSTRUCTURE ' + '("MESSAGE" "RFC822" NIL NIL NIL "7BIT" 123 ' + '(NIL "Forwarded" NIL NIL NIL NIL NIL NIL NIL "<forwarded@x>") ' + '("TEXT" "PLAIN" ("CHARSET" "UTF-8") NIL NIL "7BIT" 42 3) 5))\r\n' + 'a1 OK done\r\n')
	attached := c.read_response('a1')!.messages[0].structure or {
		assert false, 'the attached message body structure was not parsed'
		return
	}
	assert attached.mime_type() == 'message/rfc822'
	envelope := attached.message_envelope or {
		assert false, 'the attached message envelope was not retained'
		return
	}
	assert envelope.subject == 'Forwarded'
	assert envelope.message_id == '<forwarded@x>'
	nested := attached.message_structure or {
		assert false, 'the attached message MIME tree was not retained'
		return
	}
	assert nested.mime_type() == 'text/plain'
	assert nested.params['charset'] == 'UTF-8'
	assert nested.size == 42
	assert nested.lines == 3
	assert attached.lines == 5
}

fn test_several_sections_come_back_keyed() {
	header := 'Subject: hi\r\n'
	text := 'body text\r\n'
	mut c := client_over('* 1 FETCH (BODY[HEADER] {${header.len}}\r\n${header} ' + 'BODY[TEXT] {${text.len}}\r\n${text} ' + 'BODY[]<1024> "partial")\r\n' + 'a1 OK done\r\n')
	msg := c.read_response('a1')!.messages[0]
	assert msg.sections['BODY[HEADER]'] == header
	assert msg.sections['BODY[TEXT]'] == text
	// A partial fetch is a section of its own, keyed by where it started.
	assert msg.sections['BODY[]<1024>'] == 'partial'
	// With three of them there is no single body to return.
	assert msg.body() == ''
}

fn test_a_section_specification_with_a_list_inside_it() {
	mut c := client_over('* 1 FETCH (BODY[HEADER.FIELDS (SUBJECT FROM)] "x")\r\na1 OK done\r\n')
	msg := c.read_response('a1')!.messages[0]
	assert msg.sections['BODY[HEADER.FIELDS (SUBJECT FROM)]'] == 'x'
	assert msg.body() == 'x'
}

fn test_the_rfc822_spellings_map_onto_sections() {
	mut c := client_over('* 1 FETCH (RFC822.HEADER "h" RFC822.TEXT "t" RFC822 "whole")\r\na1 OK done\r\n')
	msg := c.read_response('a1')!.messages[0]
	assert msg.sections['BODY[HEADER]'] == 'h'
	assert msg.sections['BODY[TEXT]'] == 't'
	assert msg.sections['BODY[]'] == 'whole'
	// `body` prefers the whole message when it is among them.
	assert msg.body() == 'whole'
}

fn test_an_unknown_fetch_item_does_not_derail_the_rest() {
	// An extension this module does not model sits between two it does.
	mut c := client_over('* 1 FETCH (UID 5 MODSEQ (12345) X-GM-LABELS (\\Inbox "Custom") FLAGS (\\Seen))\r\n' + 'a1 OK done\r\n')
	msg := c.read_response('a1')!.messages[0]
	assert msg.uid == 5
	assert msg.flags == ['\\Seen']
}

fn test_an_unknown_fetch_item_with_a_section_is_skipped() {
	mut c := client_over('* 1 FETCH (BINARY[1] ~{8}\r\nabcdefgh UID 7)\r\na1 OK done\r\n')
	msg := c.read_response('a1')!.messages[0]
	assert msg.uid == 7
}

fn test_internal_date() {
	mut c := client_over('* 1 FETCH (INTERNALDATE "17-Jul-1996 02:44:25 -0700")\r\na1 OK done\r\n')
	stamp := c.read_response('a1')!.messages[0].internal_date
	// 1996-07-17 02:44:25 seven hours behind UTC is 09:44:25 UTC.
	assert stamp.unix() == 837596665
}

fn test_search_and_expunge() {
	mut c := client_over('* SEARCH 2 84 882\r\na1 OK done\r\n')
	assert c.read_response('a1')!.numbers == [u32(2), 84, 882]
	mut modseq := client_over('* SEARCH 2 5 (MODSEQ 917162500)\r\na1 OK done\r\n')
	assert modseq.read_response('a1')!.numbers == [u32(2), 5]

	// A search that matched nothing sends the keyword with no numbers.
	mut empty := client_over('* SEARCH\r\na1 OK done\r\n')
	assert empty.read_response('a1')!.numbers == []

	// Each expunge renumbers what follows it, which is why 3 appears twice.
	mut e := client_over('* 3 EXPUNGE\r\n* 3 EXPUNGE\r\n* 5 EXPUNGE\r\n* 8 EXISTS\r\na1 OK done\r\n')
	res := e.read_response('a1')!
	assert res.expunged == [u32(3), 3, 5]
	assert res.exists == 8
}

fn test_status_data() {
	mut c := client_over('* STATUS "Work/&AMk-t&AOk-" (MESSAGES 231 SIZE 5000000000 UIDNEXT 44292 UNSEEN 3)\r\n' + 'a1 OK done\r\n')
	status := c.read_response('a1')!.statuses[0]
	assert status.name == 'Work/Été'
	assert status.messages == 231
	assert status.uid_next == 44292
	assert status.unseen == 3
	assert status.recent == 0
}

fn test_capability() {
	mut c := client_over('* CAPABILITY IMAP4rev1 STARTTLS AUTH=PLAIN UIDPLUS MOVE\r\na1 OK done\r\n')
	assert c.read_response('a1')!.capabilities == ['IMAP4rev1', 'STARTTLS', 'AUTH=PLAIN', 'UIDPLUS',
		'MOVE']
}

fn test_a_capability_code_on_the_completion_is_read_too() {
	mut c := client_over('a1 OK [CAPABILITY IMAP4rev1 IDLE] Logged in\r\n')
	assert c.read_response('a1')!.capabilities == ['IMAP4rev1', 'IDLE']
}

fn test_a_refusal_becomes_an_error() {
	mut c := client_over('a1 NO [AUTHENTICATIONFAILED] Invalid credentials\r\n')
	c.read_response('a1') or {
		assert err.msg().contains('Invalid credentials')
		mut bad := client_over('a1 BAD Missing argument\r\n')
		bad.read_response('a1') or {
			assert err.msg().contains('Missing argument')
			return
		}
		assert false, 'a BAD completion must not be reported as success'
		return
	}
	assert false, 'a NO completion must not be reported as success'
}

fn test_a_completion_for_another_tag_is_an_error() {
	// Answering the wrong tag means the client and the server disagree about
	// which command is in flight, which nothing later can recover from.
	mut c := client_over('a9 OK done\r\n')
	c.read_response('a1') or {
		assert err.msg().contains('a9')
		return
	}
	assert false, 'a completion for another tag must not be accepted'
}

fn test_an_untagged_bye_closes_the_session() {
	mut c := client_over('* BYE Autologout; idle for too long\r\na1 OK done\r\n')
	c.read_response('a1') or {
		assert err.msg().contains('server closed the session')
		assert !c.is_open
		return
	}
	assert false, 'an unsolicited BYE must end the outstanding command'
}

fn test_an_unknown_untagged_response_skips_its_literals() {
	mut c := client_over('* XDATA {3}\r\nabc\r\na1 OK done\r\n')
	assert c.read_response('a1')!.status == .ok
}

fn test_unknown_response_text_ending_like_a_literal_stays_text() {
	mut c := client_over('* X-STATUS note {3}\r\na1 OK done\r\n')
	assert c.read_response('a1')!.status == .ok
}

fn test_an_unknown_response_skips_literals_inside_extension_arguments() {
	mut c := client_over('* METADATA "INBOX" (/shared/comment {3}\r\nfoo /private/comment {3}\r\nbar)\r\na1 OK done\r\n')
	assert c.read_response('a1')!.status == .ok
}

fn test_an_unknown_response_skips_multiple_top_level_literals() {
	mut c := client_over('* ACL {5}\r\nINBOX {3}\r\nbob lr\r\na1 OK done\r\n')
	assert c.read_response('a1')!.status == .ok
	mut after_atom := client_over('* ACL INBOX {3}\r\nbob lr\r\na1 OK done\r\n')
	assert after_atom.read_response('a1')!.status == .ok
}

fn test_malformed_internal_dates_return_errors() {
	for stamp in ['32-Jan-2026 00:00:00 +0000', '29-Feb-2025 00:00:00 +0000',
		'01-Jan-2026 24:00:00 +0000', '01-Jan-2026 00:60:00 +0000', '01-Jan-2026 00:00:60 +0000',
		'01-Jan-2026 00:00:00 +2460', 'xx-Jan-2026 00:00:00 +0000', '01-Jan-20x6 00:00:00 +0000'] {
		mut c := client_over('* 1 FETCH (INTERNALDATE "${stamp}")\r\na1 OK done\r\n')
		c.read_response('a1') or { continue }
		assert false, '`${stamp}` must be reported as a malformed INTERNALDATE'
	}
}

fn test_a_completion_with_no_text_is_tolerated() {
	// Out of spec, but failing the whole response over a missing pleasantry
	// helps nobody.
	mut c := client_over('a1 OK\r\n')
	assert c.read_response('a1')!.status == .ok
}

fn test_a_bare_lf_line_ending_is_tolerated() {
	mut c := client_over('* 4 EXISTS\na1 OK done\n')
	assert c.read_response('a1')!.exists == 4
}

fn test_a_literal_announcing_more_than_it_sends_is_refused() {
	mut c := client_over('* 1 FETCH (BODY[] {100}\r\nshort)\r\na1 OK done\r\n')
	c.read_response('a1') or { return }
	assert false, 'a truncated literal must not be accepted'
}

fn test_an_absurd_literal_size_is_refused_before_allocating() {
	mut c := client_over('* 1 FETCH (BODY[] {4294967295}\r\n')
	c.read_response('a1') or {
		assert err.msg().contains('limit')
		return
	}
	assert false, 'a literal past the cap must be refused'
}

fn test_esearch_keeps_its_ranges() {
	// RFC 4731 answers with a sequence set rather than a flat list, which is
	// the whole point: a result covering a large mailbox is a few ranges and
	// millions of numbers.
	mut c := client_over('* ESEARCH (TAG "a1") UID MIN 2 COUNT 50000 ALL 1:49999,60000\r\n' + 'a1 OK done\r\n')
	res := c.read_response('a1')!
	assert res.has_set
	assert res.set.str() == '1:49999,60000'
	assert res.set.len() == 2
}

fn test_esearch_handles_an_open_range() {
	// `*` is a list wildcard and so not an atom character, which is why the
	// set needs a reader of its own.
	mut c := client_over('* ESEARCH (TAG "a1") ALL 5:*\r\na1 OK done\r\n')
	assert c.read_response('a1')!.set.str() == '5:*'
}

fn test_a_search_that_matched_nothing_in_the_esearch_form() {
	// RFC 4731 leaves ALL out entirely when nothing matched.
	mut c := client_over('* ESEARCH (TAG "a1") UID COUNT 0\r\na1 OK done\r\n')
	res := c.read_response('a1')!
	assert !res.has_set
	assert res.set.is_empty()
}

fn test_single_numbers_collapse_into_ranges() {
	// The whole point of the set: four numbers go out as one range, because a
	// command line is not obliged to be long enough for the alternative.
	assert seq_set([u32(1), 2, 3, 4]).str() == '1:4'
	assert seq_set([u32(4), 3, 2, 1]).str() == '1:4'
	assert seq_set([u32(2), 84, 882]).str() == '2,84,882'
	assert seq_set([u32(1), 2, 3, 7, 8, 12]).str() == '1:3,7:8,12'
}

fn test_a_large_run_stays_short_on_the_wire() {
	mut all := []u32{}
	for i in u32(1) .. 50001 {
		all << i
	}
	set := seq_set(all)
	assert set.str() == '1:50000'
	assert set.len() == 1
}

fn test_duplicates_and_overlaps_fold_together() {
	assert seq_set([u32(5), 5, 5]).str() == '5'
	mut s := seq_range(1, 10)
	s.add_range(5, 20)
	assert s.str() == '1:20'
	s.add_range(21, 21)
	assert s.str() == '1:21'
	// A gap of one is not a gap.
	mut t := seq_range(1, 3)
	t.add_range(4, 6)
	assert t.str() == '1:6'
	// A gap of two is.
	mut u := seq_range(1, 3)
	u.add_range(5, 6)
	assert u.str() == '1:3,5:6'
}

fn test_the_star_stands_for_the_last_message() {
	assert seq_all().str() == '1:*'
	assert seq_range(5, seq_star).str() == '5:*'
	assert seq_range(seq_star, seq_star).str() == '*'
	// `*` is the largest value there is, so a range given the other way round
	// still ends at it.
	assert seq_range(seq_star, 5).str() == '5:*'
}

fn test_the_largest_number_is_not_the_star() {
	assert parse_seq_set('4294967295')!.str() == '4294967295'
	assert seq_set([u32(0xffffffff)]).str() == '4294967295'
}

fn test_an_open_range_swallows_what_follows_it() {
	mut s := seq_range(5, seq_star)
	s.add(9)
	s.add_range(100, 200)
	assert s.str() == '5:*'
	s.add(1)
	assert s.str() == '1,5:*'
}

fn test_ranges_are_ordered() {
	mut s := SeqSet{}
	s.add(100)
	s.add(3)
	s.add(50)
	assert s.str() == '3,50,100'
}

fn test_empty_set_renders_to_nothing() {
	s := SeqSet{}
	assert s.is_empty()
	assert s.str() == ''
	assert seq_set([]).is_empty()
}

fn test_parse_round_trip() {
	for text in ['1', '1:4', '2,84,882', '1:3,7:8,12', '5:*', '*', '1:*'] {
		assert parse_seq_set(text)!.str() == text, 'round trip failed for ${text}'
	}
	// A set written the long way comes back the short way, which is the same
	// set.
	assert parse_seq_set('1,2,3')!.str() == '1:3'
	assert parse_seq_set('4:2')!.str() == '2:4'
	assert parse_seq_set('')!.is_empty()
}

fn test_parse_rejects_what_is_not_a_set() {
	for bad in ['0', 'a', '1:', ':4', '1,,2', '4294967296', '1:2:3'] {
		parse_seq_set(bad) or { continue }
		assert false, '`${bad}` is not a sequence set but was accepted'
	}
}

fn test_contains() {
	s := parse_seq_set('1:3,7,10:*')!
	assert s.contains(1)
	assert s.contains(3)
	assert !s.contains(4)
	assert s.contains(7)
	assert !s.contains(8)
	assert s.contains(10)
	assert s.contains(999999)
}

fn test_numbers_expands_a_closed_set() {
	assert parse_seq_set('1:3,7')!.numbers()! == [u32(1), 2, 3, 7]
	// An open set has no end the client knows, so it cannot be expanded.
	parse_seq_set('5:*')!.numbers() or { return }
	assert false, 'expanding an open range must fail'
}

// The vectors below come from RFC 3501 section 5.1.3 and RFC 2152, plus the
// mailbox names real servers hand out. They were cross-checked against
// Python's `utf-7` codec with `/` swapped for `,`, which is the same encoding
// arrived at independently.
fn test_ascii_passes_through() {
	for s in ['INBOX', 'Sent', 'Work/Reports', 'a b c', '~/Mail', 'x!\$%*()[]{}#'] {
		assert utf7_encode(s) == s
		assert utf7_decode(s)! == s
	}
}

fn test_the_shift_character_stands_for_itself() {
	assert utf7_encode('A&B') == 'A&-B'
	assert utf7_decode('A&-B')! == 'A&B'
	assert utf7_encode('&') == '&-'
	assert utf7_decode('&-')! == '&'
	assert utf7_encode('&&') == '&-&-'
	assert utf7_decode('&-&-')! == '&&'
}

fn test_rfc_examples() {
	// The two names RFC 3501 prints, one Japanese and one mixed.
	assert utf7_decode('~peter/mail/&U,BTFw-/&ZeVnLIqe-')! == '~peter/mail/台北/日本語'
	assert utf7_encode('~peter/mail/台北/日本語') == '~peter/mail/&U,BTFw-/&ZeVnLIqe-'
	// RFC 2060's own example of the ampersand escape.
	assert utf7_decode('&-')! == '&'
}

fn test_round_trip() {
	names := [
		'Rapports 2026',
		'Éléments envoyés',
		'Корзина',
		'垃圾桶',
		'受信トレイ',
		'📨 Newsletters',
		'a&b',
		'&&&',
		'Travail/Clients/Société Générale',
		'√±≈',
		'\x01control',
		'ünïcödé/nëstèd/pàth',
	]
	for name in names {
		encoded := utf7_encode(name)
		// The encoded form is always plain printable ASCII, which is what lets
		// a mailbox name travel as a quoted string rather than a literal.
		for ch in encoded {
			assert ch >= 0x20 && ch <= 0x7e, 'encoding ${name} left a raw octet ${ch}'
		}
		assert utf7_decode(encoded)! == name, 'round trip failed for ${name}'
	}
}

fn test_astral_plane_uses_a_surrogate_pair() {
	// U+1F4E8 is above the basic plane, so it takes two UTF-16 units, which is
	// four octets and therefore a longer base64 run.
	encoded := utf7_encode('📨')
	assert encoded == '&2D3c6A-'
	assert utf7_decode(encoded)! == '📨'
}

fn test_one_run_covers_consecutive_non_ascii() {
	// Shifting out and straight back in for each character would be the
	// superfluous shift the RFC tells servers to reject.
	assert utf7_encode('日本語').count('&') == 1
	assert utf7_encode('日a本') == '&ZeU-a&Zyw-'
}

fn test_control_characters_are_encoded() {
	// A tab is below the self-representing range, so it may not be sent bare.
	assert utf7_encode('a\tb') == 'a&AAk-b'
	assert utf7_decode('a&AAk-b')! == 'a\tb'
}

fn test_malformed_input_is_rejected() {
	// A shift that never ends.
	assert fails(fn () ! {
		utf7_decode('&AOk')!
	})
	// A character outside the base64 alphabet.
	assert fails(fn () ! {
		utf7_decode('&A!k-')!
	})
	// `/` belongs to standard base64, not this one.
	assert fails(fn () ! {
		utf7_decode('&A/k-')!
	})
	// A run holding half a UTF-16 unit.
	assert fails(fn () ! {
		utf7_decode('&AAAA-')!
	})
	// A high surrogate with nothing after it.
	assert fails(fn () ! {
		utf7_decode('&2D0-')!
	})
	// A low surrogate on its own.
	assert fails(fn () ! {
		utf7_decode('&3Og-')!
	})
}

fn test_raw_utf8_is_tolerated_on_the_way_in() {
	// Some servers ignore the convention and send UTF-8 directly. Refusing it
	// would hide their mailboxes from a caller for no gain.
	assert utf7_decode('Éléments')! == 'Éléments'
}

// fails reports whether `f` returned an error, which keeps the negative cases
// above to one line each.
fn fails(f fn () !) bool {
	f() or { return true }
	return false
}
