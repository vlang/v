module engine

import viltrum.http1

// WebSocket connections on the worker: after the 101 the same Conn reads frames
// instead of requests. Frames are unmasked in place and a message that came in one
// frame reaches the handler as a view into the read buffer; only a fragmented one is
// copied, into a buffer the Conn keeps. Sends append to the write buffer, which the
// event loop flushes as it does responses.

// ws_held_max caps the fragmented messages a worker joins at once, all connections
// together: each may reach max_message, so many clients sending fragments without FIN
// (CVE-2026-48779) would otherwise hold max_message each. Past it a message closes with
// 1013 (try again later).
const ws_held_max = 64 * 1024 * 1024

// ws_open takes the connection over after the upgrade response; the Ctx still holds
// the upgrade request for on_open.
fn (mut w Worker) ws_open(mut c Conn) {
	c.go_live()
	c.ws = w.ctx.ws
	c.ws_proto = i16(w.ctx.ws_proto)
	c.data = nil
	c.ws_frag = 0
	c.ws_closing = false
	c.live.ws_code = 1006 // until a Close says otherwise
	c.reading = false
	if !isnil(c.ws.on_open) {
		mut s := w.ws_lend(mut c)
		c.ws.on_open(mut s, mut w.ctx)
		w.ws_take(mut c)
	}
}

// ws_process handles every whole frame buffered in c.io.rbuf and compacts what is left
// (the start of the next frame).
pub fn (mut w Worker) ws_process(mut c Conn) {
	mut off := 0
	for !c.close_after && c.io.wbuf.len < w.opts.max_pending {
		avail := c.io.rbuf.len - off
		if avail < 2 {
			break
		}
		p := unsafe { &u8(c.io.rbuf.data) + off }
		b0 := unsafe { p[0] }
		b1 := unsafe { p[1] }
		op := b0 & 0x0f
		fin := b0 & 0x80 != 0
		control := op & 0x08 != 0
		mut n := u64(b1 & 0x7f)
		// no extension is negotiated, so RSV bits are errors; clients must mask
		if b0 & 0x70 != 0 || b1 & 0x80 == 0 || !(op <= 2 || (op >= 8 && op <= 10))
			|| (control && (!fin || n > 125)) {
			w.ws_fail(mut c, 1002, 'protocol error')
			break
		}
		hl := if n == 126 {
			4
		} else if n == 127 {
			10
		} else {
			2
		}
		if avail < hl + 4 {
			break
		}
		if hl == 4 {
			n = u64(unsafe { p[2] }) << 8 | u64(unsafe { p[3] })
		} else if hl == 10 {
			n = 0
			for i in 2 .. 10 {
				n = n << 8 | u64(unsafe { p[i] })
			}
		}
		room := u64(c.ws.max_message) - u64(if op == 0 { c.live.ws_msg.len } else { 0 })
		if !control && n > room {
			w.ws_fail(mut c, 1009, 'message too big')
			break
		}
		total := hl + 4 + int(n)
		if avail < total {
			break // the event loop grows rbuf up to max_message
		}
		data := unsafe { p + hl + 4 }
		http1.ws_unmask(data, int(n), unsafe { p + hl })
		off += total
		match op {
			http1.ws_text, http1.ws_binary {
				if c.ws_frag != 0 {
					w.ws_fail(mut c, 1002, 'expected continuation')
					break
				}
				if fin {
					w.ws_deliver(mut c, op, http1.view(c.io.rbuf, off - int(n), int(n)))
				} else {
					if w.ws_held + int(n) > ws_held_max {
						w.ws_fail(mut c, 1013, 'try again later')
						break
					}
					c.ws_frag = op
					unsafe {
						c.live.ws_msg.len = 0
						c.live.ws_msg.push_many(data, int(n)) // cold: fragmented messages only
					}
					w.ws_held += int(n)
				}
			}
			0 {
				if c.ws_frag == 0 {
					w.ws_fail(mut c, 1002, 'unexpected continuation')
					break
				}
				if w.ws_held + int(n) > ws_held_max {
					w.ws_fail(mut c, 1013, 'try again later')
					break
				}
				unsafe { c.live.ws_msg.push_many(data, int(n)) } // cold: fragmented messages only
				w.ws_held += int(n)
				if fin {
					kind := c.ws_frag
					c.ws_frag = 0
					w.ws_deliver(mut c, kind, http1.view(c.live.ws_msg, 0, c.live.ws_msg.len))
					w.ws_held -= c.live.ws_msg.len
					unsafe {
						c.live.ws_msg.len = 0
					}
				}
			}
			http1.ws_ping {
				if !c.ws_closing {
					http1.ws_frame(mut c.io.wbuf, http1.ws_pong, data, int(n))
				}
			}
			http1.ws_close {
				w.ws_peer_close(mut c, data, int(n))
			}
			else {} // pong
		}
	}
	if c.close_after {
		off = c.io.rbuf.len
	}
	if off > 0 {
		rest := c.io.rbuf.len - off
		if rest > 0 {
			unsafe { C.memmove(c.io.rbuf.data, &u8(c.io.rbuf.data) + off, rest) }
		}
		unsafe {
			c.io.rbuf.len = rest
		}
	}
}

// ws_deliver hands one whole message to on_message; text must be valid UTF-8.
fn (mut w Worker) ws_deliver(mut c Conn, op u8, data []u8) {
	if op == http1.ws_text && !http1.valid_utf8(data.data, data.len) {
		w.ws_fail(mut c, 1007, 'invalid utf-8')
		return
	}
	if c.ws_closing || isnil(c.ws.on_message) {
		return
	}
	mut s := w.ws_lend(mut c)
	c.ws.on_message(mut s, http1.WsMessage{
		binary: op == http1.ws_binary
		data:   data
	})
	w.ws_take(mut c)
}

// ws_peer_close answers the client's Close (unless ours went out first) and closes
// the connection once the answer is sent.
fn (mut w Worker) ws_peer_close(mut c Conn, data &u8, n int) {
	mut code := 1005 // no status
	if n >= 2 {
		code = int(u16(unsafe { data[0] }) << 8 | u16(unsafe { data[1] }))
	}
	if n == 1 || (n >= 2 && !http1.ws_valid_close_code(code)) {
		w.ws_fail(mut c, 1002, 'bad close code')
		return
	}
	if n > 2 && !http1.valid_utf8(unsafe { data + 2 }, n - 2) {
		w.ws_fail(mut c, 1007, 'invalid utf-8')
		return
	}
	if !c.ws_closing {
		http1.ws_close_frame(mut c.io.wbuf, if n >= 2 { code } else { 0 }, '')
		c.ws_closing = true
	}
	c.live.ws_code = code
	c.close_after = true
}

// ws_fail sends a Close with code and closes the connection once it is out.
fn (mut w Worker) ws_fail(mut c Conn, code int, reason string) {
	if !c.ws_closing {
		http1.ws_close_frame(mut c.io.wbuf, code, reason)
		c.ws_closing = true
	}
	c.live.ws_code = code
	c.close_after = true
}

// ws_end runs on_close as the connection goes away, once, with the code of the Close
// that ended it (1006 when none did). Sends from on_close are dropped.
pub fn (mut w Worker) ws_end(mut c Conn) {
	h := c.ws
	if isnil(h) {
		return
	}
	c.ws_closing = true
	if !isnil(h.on_close) {
		mut s := w.ws_lend(mut c)
		h.on_close(mut s, c.live.ws_code)
		w.ws_take(mut c)
	}
	for c.live.subs.len > 0 {
		w.leave_topic(mut c, 0, mut c.live.subs, c.live.subs.len - 1)
	}
	c.ws = unsafe { nil }
	c.data = nil
}

// ws_lend points the worker's Ws at c for one callback.
fn (mut w Worker) ws_lend(mut c Conn) &http1.Ws {
	w.ctx.stat_turn++ // the callback may change a file
	mut s := &w.ws
	w.hold(mut c) // the callback may write; one from a closing connection has no Io
	s.out = c.io.wbuf
	s.data = c.data
	s.closing = c.ws_closing
	s.h = c.ws
	s.proto = int(c.ws_proto)
	s.me = http1.WsId{
		worker: s.worker
		fd:     c.fd
		gen:    c.gen
	}
	return s
}

// ws_take takes back what a callback changed. A close() in it waits for the
// client's Close, under the read timeout.
fn (mut w Worker) ws_take(mut c Conn) {
	c.io.wbuf = w.ws.out
	c.data = w.ws.data
	if w.ws.closing && !c.ws_closing {
		c.ws_closing = true
		c.live.ws_code = 1000
	}
	if w.ws.subs.len > 0 || w.ws.posts.len > 0 {
		w.apply_topics(mut c, 0, mut c.live.subs, mut w.ws.subs, mut w.ws.posts, c.ws_closing)
	}
}

// Topic is one topic's subscribers on this worker: WebSocket connections and streams
// alike, each getting only the messages of its kind. A subscriber is a connection and
// the HTTP/2 stream on it (ids), 0 for the connection itself: a WebSocket, or an
// HTTP/1.1 stream.
@[heap]
struct Topic {
	name string
mut:
	conns []&Conn
	ids   []u32
}

// apply_topics carries out what a WebSocket or stream callback asked for besides
// sends: subscriptions (none once closing), then publishes, which go through the hub
// to every worker (this one included). The subscriber is c's stream id (0 for c
// itself), and mine the topics it is in.
fn (mut w Worker) apply_topics(mut c Conn, id u32, mut mine []&Topic, mut subs []http1.WsSub, mut posts []&http1.WsPost, closing bool) {
	for i in 0 .. subs.len {
		sub := unsafe { &subs[i] } // not a copy, which V -prod would pin around each call
		if sub.on {
			if !closing {
				w.join_topic(mut c, id, mut mine, sub.topic)
			}
		} else {
			for k in 0 .. mine.len {
				if mine[k].name == sub.topic {
					w.leave_topic(mut c, id, mut mine, k)
					break
				}
			}
		}
	}
	subs.clear()
	for i in 0 .. posts.len {
		if !isnil(w.hub) {
			w.hub.post(posts[i])
		}
		posts[i] = unsafe { nil }
	}
	posts.clear()
}

fn (mut w Worker) join_topic(mut c Conn, id u32, mut mine []&Topic, name string) {
	for k in 0 .. mine.len {
		if mine[k].name == name {
			return
		}
	}
	mut t := w.topics[name] or {
		nt := &Topic{
			name: name
		}
		w.topics[name] = nt
		nt
	}
	t.conns << c
	t.ids << id
	mine << t
}

// leave_topic takes subscriber (c, id) out of mine[k], its k-th topic, and drops the
// topic once nobody is left.
fn (mut w Worker) leave_topic(mut c Conn, id u32, mut mine []&Topic, k int) {
	mut t := mine[k]
	for i in 0 .. t.conns.len {
		if voidptr(t.conns[i]) == voidptr(c) && t.ids[i] == id {
			last := t.conns.len - 1
			t.conns[i] = t.conns[last]
			t.ids[i] = t.ids[last]
			t.conns.delete_last()
			t.ids.delete_last()
			break
		}
	}
	if t.conns.len == 0 {
		w.topics.delete(t.name)
	}
	mine[k] = mine[mine.len - 1]
	mine.delete_last()
}

// deliver writes one posted message to the connections it is for on this worker
// and lists those in touched for the event loop to flush.
pub fn (mut w Worker) deliver(p &http1.WsPost, conns &FdTable, mut touched []&Conn) {
	if p.topic.len == 0 {
		mut c := conns.get(p.to.fd)
		if isnil(c) || c.gen != p.to.gen {
			return
		}
		if p.op == http1.stream_data {
			if !isnil(c.h2) {
				w.h2_st_push(mut c, p.stream, p, mut touched)
			} else if !isnil(c.st) && c.live.st_serial == p.stream {
				w.st_push(mut c, p, mut touched)
			}
		} else if !isnil(c.ws) {
			w.ws_push(mut c, p, mut touched)
		}
		return
	}
	t := w.topics[p.topic] or { return }
	// from the end: an HTTP/2 stream too slow to keep is reset on the spot, which takes
	// it out of the topic, and what moves into its place has been written to already
	for i := t.conns.len - 1; i >= 0; i-- {
		mut c := t.conns[i]
		id := t.ids[i]
		if c.gen == p.skip.gen && c.fd == p.skip.fd && w.ws.worker == p.skip.worker
			&& (id == 0 || id == p.skip_stream) {
			continue
		}
		if p.op == http1.stream_data {
			if id != 0 {
				w.h2_st_push(mut c, id, p, mut touched)
			} else if !isnil(c.st) {
				w.st_push(mut c, p, mut touched)
			}
		} else if !isnil(c.ws) {
			w.ws_push(mut c, p, mut touched)
		}
	}
}

// ws_push appends p to c's output. A client that has let more than four times
// max_pending pile up unread is too slow to keep: it is closed with 1008.
fn (mut w Worker) ws_push(mut c Conn, p &http1.WsPost, mut touched []&Conn) {
	if c.ws_closing || c.close_after {
		return
	}
	w.lend(mut c)
	if c.io.wbuf.len - c.io.woff > 4 * w.opts.max_pending {
		w.ws_fail(mut c, 1008, 'too slow')
	} else {
		http1.ws_frame(mut c.io.wbuf, p.op, p.data.data, p.data.len)
	}
	if !c.touched {
		c.touched = true
		touched << c
	}
}
