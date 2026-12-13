module coap

import net
import time

// RequestOptions configures one CoAP request.
@[params]
pub struct RequestOptions {
pub mut:
	payload        []u8
	content_format ?u16
	// query is appended as Uri-Query options, without the leading `?`.
	query string
	// confirmable selects CON (retransmitted) over NON (sent once).
	confirmable bool = true
	// options are extra options, merged and sorted with the generated ones.
	options []Option
}

// Client is a synchronous CoAP client bound to one server address.
pub struct Client {
pub:
	address string
mut:
	conn       &net.UdpConn = unsafe { nil }
	options    ClientOptions
	next_id    u16
	next_token u16
}

// ClientOptions configures retransmission.
@[params]
pub struct ClientOptions {
pub mut:
	// timeout is the initial retransmission timeout (CoAP's ACK_TIMEOUT).
	timeout time.Duration = 2 * time.second
	// max_retransmit is the number of retransmissions after the first send.
	max_retransmit int = 4
}

// new_client opens a UDP socket towards address (`host:port`).
pub fn new_client(address string, options ClientOptions) !&Client {
	conn := net.dial_udp(address)!
	return &Client{
		address: address
		conn:    conn
		options: options
	}
}

// close releases the socket.
pub fn (mut c Client) close() ! {
	c.conn.close()!
}

fn (mut c Client) next_message_id() u16 {
	c.next_id = if c.next_id == 0xffff { u16(1) } else { c.next_id + 1 }
	return c.next_id
}

fn (mut c Client) next_token() []u8 {
	c.next_token = if c.next_token == 0xffff { u16(1) } else { c.next_token + 1 }
	mut token := u16_bytes(c.next_token)
	token << u16_bytes(u16(time.now().unix_nano() & 0xffff))
	return token
}

// request sends method with the given options and waits for the response.
pub fn (mut c Client) request(method u8, path string, opts RequestOptions) !Message {
	mut options := uri_path_options(path)
	if opts.query != '' {
		for q in opts.query.trim_left('?').split('&') {
			if q != '' {
				options << string_option(opt_uri_query, q)
			}
		}
	}
	if cf := opts.content_format {
		options << uint_option(opt_content_format, u32(cf))
	}
	options << opts.options
	options.sort(a.number < b.number)
	token := c.next_token()
	request := Message{
		msg_type:   if opts.confirmable { MessageType.con } else { MessageType.non }
		code:       method
		message_id: c.next_message_id()
		token:      token
		options:    options
		payload:    opts.payload
	}
	encoded := request.encode()!
	remote := c.conn.sock.remote() or { return error('coap: no remote address') }
	expected := remote.str()
	mut buf := []u8{len: 65535}
	mut wait := c.options.timeout
	mut attempt := 0
	mut acked := false
	for {
		c.conn.write(encoded)!
		mut deadline := time.now().add(wait)
		for {
			if deadline - time.now() <= 0 {
				break
			}
			c.conn.set_read_deadline(deadline)
			n, from := c.conn.read(mut buf) or { break }
			if from.str() != expected {
				continue
			}
			resp := decode(buf[..n]) or { continue }
			// Empty acknowledgements and resets carry no token (RFC 7252 section 4.4).
			if resp.msg_type in [.ack, .rst] {
				if resp.message_id != request.message_id || acked {
					continue
				}
				if resp.msg_type == .rst {
					return err_reset
				}
				if !opts.confirmable {
					continue
				}
				if resp.code == code_empty {
					acked = true
					deadline = time.now().add(wait * 2)
					continue
				}
			}
			if !is_response(resp.code) || resp.token != token {
				continue
			}
			if resp.msg_type == .con {
				ack := Message{
					msg_type:   .ack
					message_id: resp.message_id
				}
				c.conn.write(ack.encode()!)!
			}
			return resp
		}
		if acked || !opts.confirmable || attempt >= c.options.max_retransmit {
			return err_no_response
		}
		attempt++
		wait = wait * 2
	}
	return err_no_response
}

// get performs a GET request.
pub fn (mut c Client) get(path string) !Message {
	return c.request(code_get, path, RequestOptions{})
}

// get_with performs a GET request with extra options.
pub fn (mut c Client) get_with(path string, opts RequestOptions) !Message {
	return c.request(code_get, path, opts)
}

// post performs a POST request with a payload.
pub fn (mut c Client) post(path string, payload []u8, content_format ?u16) !Message {
	return c.request(code_post, path, RequestOptions{
		payload:        payload
		content_format: content_format
	})
}

// put performs a PUT request with a payload.
pub fn (mut c Client) put(path string, payload []u8, content_format ?u16) !Message {
	return c.request(code_put, path, RequestOptions{
		payload:        payload
		content_format: content_format
	})
}

// delete performs a DELETE request.
pub fn (mut c Client) delete(path string) !Message {
	return c.request(code_delete, path, RequestOptions{})
}
