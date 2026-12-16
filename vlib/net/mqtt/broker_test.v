module mqtt

import net
import time

// TestBroker is a Broker running in a background thread, for tests.
struct TestBroker {
mut:
	broker &Broker
	thread thread
}

// start_broker_for_test binds an ephemeral port and serves it in the
// background.
fn start_broker_for_test() !TestBroker {
	mut b := new_broker(BrokerOptions{
		address: '127.0.0.1:0'
	})!
	return TestBroker{
		broker: b
		thread: spawn serve_test_broker(mut b)
	}
}

fn serve_test_broker(mut b Broker) {
	b.serve() or {}
}

// stop shuts the broker down and waits for its serving thread.
fn (mut tb TestBroker) stop() {
	tb.broker.stop()
	tb.thread.wait()
}

// connect_plain connects a client that ignores incoming messages.
fn connect_plain(port int, client_id string) !&Client {
	return dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect: ConnectOptions{
			client_id:  client_id
			keep_alive: 30 * time.second
		}
	})
}

// connect_collector connects a client that forwards every message to
// messages.
fn connect_collector(port int, client_id string, messages chan Publish) !&Client {
	return dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect:    ConnectOptions{
			client_id:  client_id
			keep_alive: 30 * time.second
		}
		on_message: fn [messages] (topic string, payload []u8) {
			messages.try_push(Publish{
				topic:   topic
				payload: payload
			})
		}
	})
}

// receive_message waits for the next message delivered to a collector.
fn receive_message(messages chan Publish, timeout time.Duration) !Publish {
	select {
		msg := <-messages {
			return msg
		}
		timeout {
			return error('mqtt test: timed out waiting for a message')
		}
	}
	return error('mqtt test: unreachable')
}

// expect_no_message asserts that nothing is delivered within the timeout.
fn expect_no_message(messages chan Publish, timeout time.Duration) {
	select {
		msg := <-messages {
			assert false, 'unexpected message on ${msg.topic}'
		}
		timeout {
		}
	}
}

fn test_filter_matching() {
	assert filter_matches('a/b', 'a/b')
	assert !filter_matches('a/b', 'a/c')
	assert filter_matches('a/+/c', 'a/b/c')
	assert !filter_matches('a/+/c', 'a/b/c/d')
	assert !filter_matches('a/+/c', 'a/b')
	assert filter_matches('a/#', 'a')
	assert filter_matches('a/#', 'a/b/c')
	assert filter_matches('#', 'a/b')
	// Wildcards never match the $ namespace at the first level.
	assert !filter_matches('#', '$SYS/broker')
	assert !filter_matches('+/broker', '$SYS/broker')
	assert filter_matches('$SYS/#', '$SYS/broker')
	assert filter_matches('$SYS/broker', '$SYS/broker')
}

fn test_filter_validation() {
	assert valid_filter('a/b')
	assert valid_filter('a/+/c')
	assert valid_filter('a/#')
	assert valid_filter('#')
	assert valid_filter('+/+')
	assert !valid_filter('')
	assert !valid_filter('a/#/c')
	assert !valid_filter('a/b#')
	assert !valid_filter('a/b+')
	assert !valid_filter('a/+b')
	assert valid_topic_name('a/b')
	assert !valid_topic_name('')
	assert !valid_topic_name('a/+')
	assert !valid_topic_name('a/#')
}

fn test_broker_qos0_roundtrip() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'qos0-sub', messages)!
	mut publisher := connect_plain(port, 'qos0-pub')!
	ack := sub.subscribe_topics(['plain/topic'], .at_most_once)!
	assert ack.reason_codes == [u8(0)]
	publisher.publish_string('plain/topic', 'zero', .at_most_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'plain/topic'
	assert msg.payload == 'zero'.bytes()
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_wildcards() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	plus_messages := chan Publish{cap: 16}
	hash_messages := chan Publish{cap: 16}
	mut plus := connect_collector(port, 'wild-plus', plus_messages)!
	mut hash := connect_collector(port, 'wild-hash', hash_messages)!
	plus.subscribe_topics(['a/+/c'], .at_most_once)!
	hash.subscribe_topics(['a/#'], .at_most_once)!
	mut publisher := connect_plain(port, 'wild-pub')!
	publisher.publish_string('a/b/c', 'one', .at_most_once, false)!
	assert receive_message(plus_messages, 5 * time.second)!.topic == 'a/b/c'
	assert receive_message(hash_messages, 5 * time.second)!.topic == 'a/b/c'
	// One level too deep for `+`, still matched by `#`.
	publisher.publish_string('a/b/c/d', 'two', .at_most_once, false)!
	assert receive_message(hash_messages, 5 * time.second)!.topic == 'a/b/c/d'
	expect_no_message(plus_messages, 300 * time.millisecond)
	// `a/#` also matches the parent level itself.
	publisher.publish_string('a', 'three', .at_most_once, false)!
	assert receive_message(hash_messages, 5 * time.second)!.topic == 'a'
	expect_no_message(plus_messages, 300 * time.millisecond)
	plus.disconnect()!
	hash.disconnect()!
	publisher.disconnect()!
}

fn test_broker_dollar_topics_are_not_wildcarded() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	hash_messages := chan Publish{cap: 16}
	sys_messages := chan Publish{cap: 16}
	mut hash := connect_collector(port, 'dollar-hash', hash_messages)!
	mut sys := connect_collector(port, 'dollar-sys', sys_messages)!
	hash.subscribe_topics(['#'], .at_most_once)!
	sys.subscribe_topics(['$SYS/#'], .at_most_once)!
	mut publisher := connect_plain(port, 'dollar-pub')!
	publisher.publish_string('$SYS/broker/uptime', '42', .at_most_once, false)!
	assert receive_message(sys_messages, 5 * time.second)!.topic == '$SYS/broker/uptime'
	expect_no_message(hash_messages, 300 * time.millisecond)
	hash.disconnect()!
	sys.disconnect()!
	publisher.disconnect()!
}

fn test_broker_retained_messages() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	mut publisher := connect_plain(port, 'ret-pub')!
	publisher.publish_string('retained/topic', 'kept', .at_least_once, true)!
	stored := tb.broker.retained('retained/topic') or { panic('no retained message') }
	assert stored.payload == 'kept'.bytes()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'ret-sub', messages)!
	sub.subscribe_topics(['retained/#'], .at_least_once)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'retained/topic'
	assert msg.payload == 'kept'.bytes()
	// A zero-length retained payload clears the stored message.
	publisher.publish('retained/topic', []u8{}, .at_least_once, true)!
	if _ := tb.broker.retained('retained/topic') {
		assert false, 'retained message was not cleared'
	}
	late_messages := chan Publish{cap: 16}
	mut late := connect_collector(port, 'ret-late', late_messages)!
	late.subscribe_topics(['retained/#'], .at_most_once)!
	expect_no_message(late_messages, 300 * time.millisecond)
	publisher.disconnect()!
	sub.disconnect()!
	late.disconnect()!
}

fn test_broker_unsubscribe() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'unsub-sub', messages)!
	mut publisher := connect_plain(port, 'unsub-pub')!
	sub.subscribe_topics(['unsub/topic'], .at_most_once)!
	publisher.publish_string('unsub/topic', 'before', .at_most_once, false)!
	assert receive_message(messages, 5 * time.second)!.payload == 'before'.bytes()
	sub.unsubscribe(['unsub/topic'])!
	publisher.publish_string('unsub/topic', 'after', .at_most_once, false)!
	expect_no_message(messages, 300 * time.millisecond)
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_v5_client() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect:    ConnectOptions{
			client_id:  'v5-sub'
			version:    .v5_0
			keep_alive: 30 * time.second
		}
		on_message: fn [messages] (topic string, payload []u8) {
			messages.try_push(Publish{
				topic:   topic
				payload: payload
			})
		}
	})!
	mut publisher := dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect: ConnectOptions{
			client_id:  'v5-pub'
			version:    .v5_0
			keep_alive: 30 * time.second
		}
	})!
	ack := sub.subscribe([Subscription{ filter: 'v5/topic', qos: .at_least_once, no_local: true }])!
	assert ack.reason_codes == [u8(1)]
	sub.publish_string('v5/topic', 'local', .at_least_once, false)!
	publisher.publish_string('v5/topic', 'five', .at_least_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'v5/topic'
	assert msg.payload == 'five'.bytes()
	unsub := sub.unsubscribe(['v5/topic'])!
	assert unsub.packet_id > 0
	sub.disconnect()!
	publisher.disconnect()!
}

// raw_connect opens a TCP connection and completes a CONNECT handshake with
// the given options, returning the connection once CONNACK arrived.
fn raw_connect(port int, options ConnectOptions) !&net.TcpConn {
	mut conn := net.dial_tcp('127.0.0.1:${port}')!
	write_all(mut conn, Packet(Connect{
		options: options
	}).encode(options.version)!)!
	ack_frame := read_frame(mut conn)!
	ack := decode_with_version(ack_frame, options.version)!
	assert ack is ConnAck
	return conn
}

fn test_broker_qos1_roundtrip() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'qos1-sub', messages)!
	mut publisher := connect_plain(port, 'qos1-pub')!
	ack := sub.subscribe_topics(['qos1/topic'], .at_least_once)!
	assert ack.reason_codes == [u8(1)]
	publisher.publish_string('qos1/topic', 'once', .at_least_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'qos1/topic'
	assert msg.payload == 'once'.bytes()
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_qos2_roundtrip() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'qos2-sub', messages)!
	mut publisher := connect_plain(port, 'qos2-pub')!
	ack := sub.subscribe_topics(['qos2/topic'], .exactly_once)!
	assert ack.reason_codes == [u8(2)]
	publisher.publish_string('qos2/topic', 'exactly', .exactly_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'qos2/topic'
	assert msg.payload == 'exactly'.bytes()
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_downgrades_delivery_qos() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'downgrade-sub', messages)!
	mut publisher := connect_plain(port, 'downgrade-pub')!
	// The subscription only grants QoS 0, so a QoS 2 publish is delivered
	// without any acknowledgement handshake.
	sub.subscribe_topics(['downgrade/topic'], .at_most_once)!
	publisher.publish_string('downgrade/topic', 'low', .exactly_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'downgrade/topic'
	assert msg.payload == 'low'.bytes()
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_duplicate_client_id_disconnects_old() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	closed := chan bool{cap: 1}
	mut first := dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect:       ConnectOptions{
			client_id:  'same-id'
			keep_alive: 30 * time.second
		}
		on_disconnect: fn [closed] (reason ?IError) {
			closed.try_push(true)
		}
	})!
	mut second := connect_plain(port, 'same-id')!
	select {
		got := <-closed {
			assert got
		}
		5 * time.second {
			assert false, 'the old connection was not disconnected'
		}
	}
	assert !first.is_connected()
	assert second.is_connected()
	second.disconnect()!
}

fn test_broker_publishes_will_on_abrupt_close() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'will-sub', messages)!
	sub.subscribe_topics(['will/#'], .at_most_once)!
	mut conn := raw_connect(port, ConnectOptions{
		client_id:  'will-owner'
		keep_alive: 30 * time.second
		will:       Will{
			topic:   'will/topic'
			payload: 'gone'.bytes()
			qos:     .at_most_once
		}
	})!
	// Close without DISCONNECT: the broker must publish the will.
	conn.close()!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'will/topic'
	assert msg.payload == 'gone'.bytes()
	// A clean DISCONNECT discards the will.
	mut clean_conn := raw_connect(port, ConnectOptions{
		client_id: 'will-clean'
		will:      Will{
			topic:   'will/clean'
			payload: 'never'.bytes()
		}
	})!
	write_all(mut clean_conn, Packet(Disconnect{}).encode(.v3_1_1)!)!
	clean_conn.close()!
	expect_no_message(messages, 300 * time.millisecond)
	sub.disconnect()!
}

fn test_broker_keep_alive_timeout() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	mut conn := raw_connect(port, ConnectOptions{
		client_id:  'idle-client'
		keep_alive: 1 * time.second
	})!
	// Sending nothing for longer than 1.5x the keep-alive must make the
	// broker close the connection.
	time.sleep(2500 * time.millisecond)
	conn.set_read_timeout(3 * time.second)
	start := time.now()
	mut buf := []u8{len: 2}
	_ := conn.read(mut buf) or { 0 }
	elapsed := time.now() - start
	assert elapsed < 2 * time.second, 'the broker did not close an idle connection'
	conn.close()!
}

fn test_broker_overlapping_subscriptions_deliver_once() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'overlap-sub', messages)!
	mut publisher := connect_plain(port, 'overlap-pub')!
	sub.subscribe_topics(['overlap/#', 'overlap/topic'], .at_least_once)!
	publisher.publish_string('overlap/topic', 'one', .at_least_once, false)!
	assert receive_message(messages, 5 * time.second)!.topic == 'overlap/topic'
	// Both filters match, but a client gets one delivery at the highest
	// granted QoS.
	expect_no_message(messages, 300 * time.millisecond)
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_ping() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	mut conn := raw_connect(port, ConnectOptions{
		client_id: 'ping-client'
	})!
	write_all(mut conn, Packet(PingReq{}).encode(.v3_1_1)!)!
	reply := decode(read_frame(mut conn)!)!
	assert reply is PingResp
	conn.close()!
}

// dial_expect_error connects a client and reports whether the broker refused
// it. The connection is closed when it was accepted.
fn dial_expect_error(port int, client_id string) bool {
	mut c := dial_tcp('127.0.0.1:${port}', ClientOptions{
		connect: ConnectOptions{
			client_id: client_id
		}
	}) or {
		return true
	}
	c.disconnect() or {}
	return false
}

fn test_broker_max_clients() ! {
	mut b := new_broker(BrokerOptions{
		address:     '127.0.0.1:0'
		max_clients: 1
	})!
	th := spawn serve_test_broker(mut b)
	defer {
		b.stop()
		th.wait()
	}
	port := b.port()
	mut first := connect_plain(port, 'only-one')!
	assert dial_expect_error(port, 'second'), 'the broker accepted more than max_clients connections'
	first.disconnect()!
}

// Register a session without a writer so queued publications remain observable.
fn open_test_session(mut b Broker, id string) !&ClientSession {
	conn := net.dial_tcp('127.0.0.1:${b.port()}')!
	return b.open_session(new_conn_handle(conn), ConnectOptions{ client_id: id })
}

fn test_anonymous_session_avoids_existing_client_ids() ! {
	mut b := new_broker(address: '127.0.0.1:0')!
	defer { b.stop() }
	first := open_test_session(mut b, 'v-broker-1')!
	anonymous := open_test_session(mut b, '')!
	assert anonymous.client_id != first.client_id
	assert !first.closed
	assert b.clients.len == 2
}

fn test_queued_delivery_ignores_replacement_session() ! {
	mut b := new_broker(address: '127.0.0.1:0')!
	defer { b.stop() }
	first := open_test_session(mut b, 'subscriber')!
	second := open_test_session(mut b, 'subscriber')!
	assert first.closed
	msg := Publish{ topic: 'test', payload: 'value'.bytes() }
	// Simulate replacement between matching subscriptions and delivery.
	for retain in [false, true] {
		b.deliver_to(first.client_id, first.generation, msg, .at_least_once, retain)
	}
	assert second.outbox.len == 0
	assert second.outgoing.len == 0
	b.deliver_to(second.client_id, second.generation, msg, .at_least_once, false)
	assert second.outbox.len == 1
	assert second.outgoing.len == 1
}
