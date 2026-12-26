module mcp

import net.http
import sync
import time

// sse_keepalive_interval is how long an open SSE response stays silent before
// the server writes a comment on it. A write is the only way to see that the
// client closed the stream: that cancels its request, or ends its subscription.
const sse_keepalive_interval = time.second

const sse_keepalive_comment = ':\n\n'

// default_http_workers is the number of worker threads `serve_http` starts
// when `ServerConfig.http_workers` is not set. An open SSE response holds one.
const default_http_workers = 64

// SseStream carries the SSE response of one 2026-07-28 HTTP request from the
// thread that dispatches it to the HTTP worker that writes it, so that its
// notifications go out as they are produced. `closed`, `listening` and
// `subscription` change under the server's state lock, and `listening`,
// `messages`, `pushed`, `finished`, `result` and `failure` under `mutex`.
@[heap]
struct SseStream {
mut:
	mutex  &sync.Mutex     = sync.new_mutex()
	signal &sync.Semaphore = sync.new_semaphore()
	// session_id is the per-request session the stream is bound to.
	session_id string
	// messages holds the JSON-RPC messages not written yet, in order.
	messages []string
	// pushed is set once a message came before the dispatch ended, or once
	// the dispatch stayed silent for a keepalive interval: the response must
	// then be streamed.
	pushed   bool
	finished bool
	result   DispatchResult
	failure  ResponseError
	// listening marks the stream of a `subscriptions/listen` request, which
	// stays open after its dispatch ended.
	listening    bool
	subscription ListenSubscription
	// closed is set when the stream ended: the client went away, or the
	// server wrote its last message.
	closed bool
	// reserved marks a listen stream holding one of the listen slots, given
	// back when the stream ends.
	reserved bool
}

// push queues messages for the stream and wakes its writer.
fn (mut st SseStream) push(messages ...string) {
	st.mutex.lock()
	st.messages << messages
	if !st.finished {
		st.pushed = true
	}
	st.mutex.unlock()
	st.signal.post()
}

// finish records the outcome of the dispatch. A streamed response gets what is
// left of it as its last messages.
fn (mut st SseStream) finish(result DispatchResult, failure ResponseError, id string) {
	st.mutex.lock()
	st.result = result
	st.failure = failure
	if failure.code != 0 {
		st.messages << Response{
			id:    id
			error: failure
		}.encode()
	} else {
		for event in result.events {
			st.messages << event.body
		}
		st.messages << result.open_events
		if result.has_response {
			st.messages << result.response
		}
	}
	st.finished = true
	st.mutex.unlock()
	st.signal.post()
}

// start_listening turns the stream into a live subscription and queues its
// acknowledgement. The caller holds the state lock.
fn (mut st SseStream) start_listening(subscription ListenSubscription, ack string) {
	st.mutex.lock()
	st.subscription = subscription
	st.listening = true
	st.messages << ack
	st.pushed = true
	st.mutex.unlock()
	st.signal.post()
}

// end_listening queues the result that closes a subscription and lets the
// stream end after it. It reports whether the dispatch of the listen ended.
// The caller holds the state lock.
fn (mut st SseStream) end_listening(result string) bool {
	st.mutex.lock()
	st.messages << result
	st.listening = false
	finished := st.finished
	st.mutex.unlock()
	st.signal.post()
	return finished
}

// take returns the messages not written yet, and whether the stream ends after
// them.
fn (mut st SseStream) take() ([]string, bool) {
	st.mutex.lock()
	defer {
		st.mutex.unlock()
	}
	messages := st.messages
	st.messages = []string{}
	return messages, st.finished && !st.listening
}

// serve_sse_stream dispatches a 2026-07-28 request that may answer with SSE (a
// listen, a request with a progressToken or a logLevel, or one whose client
// prefers SSE) on a thread of its own. A request that ends before sending any
// notification, within a keepalive interval, is answered as usual, with the
// status its error calls for. Otherwise the answer is an SSE stream that
// carries each message as it comes, and keepalive comments while the request
// is silent, so that a client closing it cancels the request.
// `reserved` tells that the request holds a listen slot, which the stream
// gives back when it ends. `caller` is the identity of the request (see
// `Context.caller`).
fn (mut s Server) serve_sse_stream(envelope MessageEnvelope, accept AcceptModes, reserved bool, caller string) http.Response {
	mut stream := &SseStream{
		reserved: reserved
	}
	spawn s.dispatch_to_sse_stream(envelope, mut stream, caller)
	signalled := stream.signal.timed_wait(sse_keepalive_interval)
	stream.mutex.lock()
	if !signalled && !stream.finished {
		// A silent request: stream it, so that keepalives can tell whether
		// the client is still there.
		stream.pushed = true
	}
	streamed := stream.pushed
	stream.mutex.unlock()
	if !streamed {
		// The dispatch ended first, so it has set `finished`, and its
		// stream is already unbound.
		s.release_sse_listen(mut stream)
		if stream.failure.code != 0 {
			return error_http_response(.bad_request, envelope.id, stream.failure)
		}
		return s.stateless_http_response(stream.result, accept, true)
	}
	server := &s
	idle := !signalled
	mut response := json_http_response(.ok, '', event_stream_content_type)
	response.stream = fn [server, stream, idle] (mut writer http.StreamWriter) ! {
		// The server and the heap stream outlive this response: the closure
		// only needs mutable access to them.
		mut mcp_server := unsafe { server }
		mut sse := unsafe { stream }
		mcp_server.write_sse_stream(mut sse, mut writer, idle)
	}
	return response
}

// dispatch_to_sse_stream dispatches `envelope` with its notifications bound to
// `stream`, and records the outcome there.
fn (mut s Server) dispatch_to_sse_stream(envelope MessageEnvelope, mut stream SseStream, caller string) {
	result := s.dispatch_envelope_on(envelope, '', .http, stream, '', caller) or {
		stream.finish(DispatchResult{}, normalize_response_error(err), envelope.id)
		return
	}
	stream.finish(result, ResponseError{}, '')
}

// write_sse_stream writes the messages of `stream` as they come, until the
// last one, or until a write fails because the client closed the stream. While
// nothing comes, it writes a comment now and then to find out, starting with
// one when `idle` tells that the request has already been silent that long.
fn (mut s Server) write_sse_stream(mut stream SseStream, mut writer http.StreamWriter, idle bool) {
	defer {
		s.close_sse_stream(mut stream)
	}
	if idle {
		writer.write_string(sse_keepalive_comment) or { return }
	}
	for {
		messages, done := stream.take()
		for message in messages {
			writer.write_string(build_sse_response(message)) or { return }
		}
		if done {
			return
		}
		if !stream.signal.timed_wait(sse_keepalive_interval) {
			writer.write_string(sse_keepalive_comment) or { return }
		}
	}
}

// bind_sse_stream routes the notifications of the per-request session
// `session_id` to `stream`.
fn (mut s Server) bind_sse_stream(session_id string, mut stream SseStream) {
	stream.session_id = session_id
	lock s.state {
		s.state.sse_streams[session_id] = stream
	}
}

// unbind_sse_stream ends the routing that bind_sse_stream set up when its
// request is over, unless the stream holds a live subscription.
fn (mut s Server) unbind_sse_stream(stream &SseStream) {
	lock s.state {
		if !stream.listening {
			s.state.sse_streams.delete(stream.session_id)
		}
	}
}

// close_sse_stream marks a stream closed once its writer stopped. That cancels
// a request still running, and ends the subscription of a listen stream. A
// request still running unbinds its stream when it ends.
fn (mut s Server) close_sse_stream(mut stream SseStream) {
	lock s.state {
		stream.closed = true
		release_sse_listen_slot(mut s.state, mut stream)
		stream.mutex.lock()
		stream.listening = false
		finished := stream.finished
		stream.mutex.unlock()
		if finished {
			s.state.sse_streams.delete(stream.session_id)
		}
	}
}

// open_sse_listen turns the SSE stream of the per-request session `session_id`
// into a live subscription and acknowledges it. It reports false when the
// request has no stream to hold open.
fn (mut s Server) open_sse_listen(session_id string, subscription ListenSubscription) bool {
	ack := encode_listen_acknowledged(subscription.honored, subscription.id)
	lock s.state {
		mut stream := s.state.sse_streams[session_id] or { return false }
		if !stream.closed {
			stream.start_listening(subscription, ack)
		}
	}
	return true
}

// fan_out_sse_listeners pushes a notification to every HTTP listen stream that
// asked for it, tagged with the id of its subscription. A non-zero
// `task_revision` drops a stale `notifications/tasks`, as in
// `fan_out_listen_notification`.
fn (mut s Server) fan_out_sse_listeners(method string, params_json string, uri string, task_revision u64) {
	lock s.state {
		if task_revision != 0 && !is_current_task_notice(mut s.state, uri, task_revision) {
			return
		}
		for _, mut stream in s.state.sse_streams {
			if !stream.listening || !stream.subscription.honored.wants(method, uri) {
				continue
			}
			stream.push(build_notification_message(method, tag_subscription_params(params_json,
				stream.subscription.id)))
		}
	}
}

// end_sse_listeners ends every HTTP listen stream with the result that closes
// its subscription. A stream whose request is over leaves `sse_streams` at
// once: its writer, if it runs, still holds it, and nothing routes to it now.
fn (mut s Server) end_sse_listeners() {
	lock s.state {
		mut ended := []string{}
		for session_id, mut stream in s.state.sse_streams {
			if !stream.listening {
				continue
			}
			id := stream.subscription.id
			response := s.apply_stateless_result_fields(Request{
				id:     id
				method: 'subscriptions/listen'
			}, response_with_json(id, encode_listen_result(id)))
			if stream.end_listening(response.encode()) {
				ended << session_id
			}
		}
		for session_id in ended {
			s.state.sse_streams.delete(session_id)
		}
	}
}

// reserve_sse_listen takes one of the `max_sse_listeners` slots for a listen
// stream, and reports false when none is left.
fn (mut s Server) reserve_sse_listen() bool {
	lock s.state {
		if s.state.sse_listen_slots >= s.max_sse_listeners {
			return false
		}
		s.state.sse_listen_slots++
	}
	return true
}

// release_sse_listen gives back the listen slot of a stream that was not
// streamed.
fn (mut s Server) release_sse_listen(mut stream SseStream) {
	if !stream.reserved {
		return
	}
	lock s.state {
		release_sse_listen_slot(mut s.state, mut stream)
	}
}

// release_sse_listen_slot gives back the listen slot of `stream`, if it holds
// one. The caller holds the state lock.
fn release_sse_listen_slot(mut state ServerState, mut stream SseStream) {
	if stream.reserved {
		stream.reserved = false
		state.sse_listen_slots--
	}
}

// sse_listener_count counts the open HTTP listen streams.
fn (s &Server) sse_listener_count() int {
	mut count := 0
	rlock s.state {
		for _, stream in s.state.sse_streams {
			if stream.listening {
				count++
			}
		}
	}
	return count
}

// push_to_sse_stream sends `message` on the SSE stream bound to `session_id`,
// if any, and reports whether one was. The caller holds the state lock.
fn push_to_sse_stream(mut state ServerState, session_id string, message string) bool {
	mut stream := state.sse_streams[session_id] or { return false }
	if !stream.closed {
		stream.push(message)
	}
	return true
}
