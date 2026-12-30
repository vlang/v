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
	// Block1 and Block2 are managed by the block-wise transfer itself.
	options []Option
	// block_size is the preferred block size for block-wise transfers:
	// 16..1024 bytes, rounded down to a power of two (default 1024).
	block_size int = 1024
	// max_payload_size caps the reassembled Block2 response (default 1 MiB).
	max_payload_size int = 1024 * 1024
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

// exchange_on sends request on conn and waits for the matching response,
// retransmitting confirmable messages with exponential backoff.
fn exchange_on(mut conn &net.UdpConn, request Message, timeout time.Duration, max_retransmit int, confirmable bool) !Message {
	encoded := request.encode()!
	remote := conn.sock.remote() or { return error('coap: no remote address') }
	expected := remote.str()
	mut buf := []u8{len: 65535}
	mut wait := timeout
	mut attempt := 0
	mut acked := false
	for {
		conn.write(encoded)!
		mut deadline := time.now().add(wait)
		for {
			if deadline - time.now() <= 0 {
				break
			}
			conn.set_read_deadline(deadline)
			n, from := conn.read(mut buf) or { break }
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
				if !confirmable {
					continue
				}
				if resp.code == code_empty {
					acked = true
					deadline = time.now().add(wait * 2)
					continue
				}
			}
			if !is_response(resp.code) || resp.token != request.token {
				continue
			}
			if resp.msg_type == .con {
				ack := Message{
					msg_type:   .ack
					message_id: resp.message_id
				}
				ack_data := ack.encode()!
				conn.write(ack_data)!
			}
			return resp
		}
		if acked || !confirmable || attempt >= max_retransmit {
			return err_no_response
		}
		attempt++
		wait = wait * 2
	}
	return err_no_response
}

fn (mut c Client) exchange(request Message) !Message {
	confirmable := request.msg_type == .con
	return exchange_on(mut c.conn, request, c.options.timeout, c.options.max_retransmit,
		confirmable)
}

// request sends method with the given options and waits for the response.
// A payload larger than the block size is uploaded with Block1, and a
// Block2 response is reassembled automatically.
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
	for opt in opts.options {
		if opt.number == opt_block1 || opt.number == opt_block2 {
			continue
		}
		options << opt
	}
	options.sort(a.number < b.number)
	token := c.next_token()
	block_size := if opts.block_size < 16 {
		16
	} else if opts.block_size > 1024 {
		1024
	} else {
		opts.block_size
	}
	mut szx := block_szx(block_size)
	msg_type := if opts.confirmable { MessageType.con } else { MessageType.non }
	mut reply := Message{}
	if opts.payload.len > 16 << szx {
		// Block1 upload: send chunks until the server stops asking for more.
		mut offset := 0
		mut num := u32(0)
		for {
			size := 16 << szx
			end := if offset + size < opts.payload.len { offset + size } else { opts.payload.len }
			more := end < opts.payload.len
			mut request_options := options.clone()
			request_options << Block{
				num:  num
				more: more
				szx:  szx
			}.option(opt_block1)
			request_options.sort(a.number < b.number)
			request := Message{
				msg_type:   msg_type
				code:       method
				message_id: c.next_message_id()
				token:      token
				options:    request_options
				payload:    opts.payload[offset..end].clone()
			}
			resp := c.exchange(request)!
			if more {
				if resp.code != code_continue {
					return resp
				}
				ack := resp.block(opt_block1) or { return err_block_mismatch }
				if !ack.is_valid() {
					return err_bad_block
				}
				if ack.num != num || !ack.more || ack.szx > szx {
					return err_block_mismatch
				}
				offset = end
				// NUM counts blocks at the newly negotiated size.
				szx = ack.szx
				num = u32(offset / ack.size())
				if num > 0xfffff { return err_bad_block }
				continue
			}
			if resp.code == code_continue {
				return err_block_mismatch
			}
			reply = resp
			break
		}
	} else {
		request := Message{
			msg_type:   msg_type
			code:       method
			message_id: c.next_message_id()
			token:      token
			options:    options
			payload:    opts.payload
		}
		reply = c.exchange(request)!
	}
	// Block2 download: follow the more flag until the last block.
	mut block := reply.block(opt_block2) or { return reply }
	if !block.is_valid() {
		return err_bad_block
	}
	if block.num != 0 || !valid_block_payload(block, reply.payload.len) {
		return err_block_mismatch
	}
	mut assembled := reply.payload.clone()
	if assembled.len > opts.max_payload_size {
		return err_block_oversize
	}
	mut expected := block.num
	for block.more {
		expected++
		mut request_options := options.clone()
		request_options << Block{
			num:  expected
			more: false
			szx:  block.szx
		}.option(opt_block2)
		request_options.sort(a.number < b.number)
		request := Message{
			msg_type:   msg_type
			code:       method
			message_id: c.next_message_id()
			token:      token
			options:    request_options
		}
		next := c.exchange(request)!
		block = next.block(opt_block2) or { return err_block_mismatch }
		if !block.is_valid() {
			return err_bad_block
		}
		if block.num != expected || int(block.num) * block.size() != assembled.len || !valid_block_payload(block, next.payload.len) {
			return err_block_mismatch
		}
		if assembled.len + next.payload.len > opts.max_payload_size {
			return err_block_oversize
		}
		assembled << next.payload
	}
	reply.payload = assembled
	reply.set_option(block.option(opt_block2))
	return reply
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

// A non-final block must fill its advertised byte range.
fn valid_block_payload(block Block, length int) bool {
	return length <= block.size() && (!block.more || length == block.size())
}
