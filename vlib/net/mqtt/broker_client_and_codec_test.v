module mqtt

import io
import json2
import net
import time

fn test_component_names() {
	assert Component.binary_sensor.str() == 'binary_sensor'
	assert Component.alarm_control_panel.str() == 'alarm_control_panel'
	assert Component.water_heater.str() == 'water_heater'
}

fn test_discovery_topic_with_node_id() {
	d := DiscoveryConfig{
		component: .light
		node_id:   'node-1'
		object_id: 'kitchen_light'
	}
	assert d.topic() == 'homeassistant/light/node-1/kitchen_light/config'
}

fn test_discovery_topic_without_node_id() {
	d := DiscoveryConfig{
		component: .sensor
		object_id: 'living_room_temperature'
	}
	assert d.topic() == 'homeassistant/sensor/living_room_temperature/config'
}

fn test_discovery_payload_golden() ! {
	d := DiscoveryConfig{
		component:           .sensor
		object_id:           'living_room_temperature'
		name:                'Living room temperature'
		unique_id:           'living_room_temperature'
		device_class:        'temperature'
		unit_of_measurement: '°C'
		state_topic:         'home/living_room/temperature/state'
		availability_topic:  'home/status'
		state_class:         'measurement'
		device:              DeviceInfo{
			identifiers:    ['ha-discovery-1']
			name:           'Living room sensor'
			manufacturer:   'Acme'
			model:          'TH-1'
			sw_version:     '1.2.3'
			suggested_area: 'Living room'
		}
		extra:               {
			'expire_after': '60'
		}
	}
	decoded := json2.decode[map[string]json2.Any](d.payload()!)!
	mut got := map[string]string{}
	for key, value in decoded {
		if value is string {
			got[key] = value
		}
	}
	expected := {
		'name':                'Living room temperature'
		'unique_id':           'living_room_temperature'
		'device_class':        'temperature'
		'unit_of_measurement': '°C'
		'state_topic':         'home/living_room/temperature/state'
		'availability_topic':  'home/status'
		'state_class':         'measurement'
		'payload_on':          'ON'
		'payload_off':         'OFF'
		'expire_after':        '60'
	}
	assert got == expected
	device := json2.decode[DeviceInfo](json2.encode(decoded['dev']!))!
	assert device.identifiers == ['ha-discovery-1']
	assert device.name == 'Living room sensor'
	assert device.manufacturer == 'Acme'
	assert device.model == 'TH-1'
	assert device.sw_version == '1.2.3'
	assert device.suggested_area == 'Living room'
	for omitted in ['icon', 'command_topic', 'json_attributes_topic', 'node_id'] {
		assert omitted !in decoded
	}
}

fn test_discovery_payload_without_device() ! {
	plain := json2.decode[map[string]json2.Any](DiscoveryConfig{
		component: .switch
		object_id: 'relay'
	}.payload()!)!
	assert 'dev' !in plain
	assert plain['payload_on']!.str() == 'ON'
	assert plain['payload_off']!.str() == 'OFF'
}

fn test_discovery_payload_requires_object_id() {
	DiscoveryConfig{}.payload() or {
		assert err.msg().contains('object_id')
		return
	}
	assert false, 'expected an error'
}

// CapturedPublish is one PUBLISH received by the test broker.
struct CapturedPublish {
	topic   string
	payload string
	qos     QoS
	retain  bool
}

// discovery_broker is a minimal single-connection MQTT broker: it answers the
// handshake and records every PUBLISH it receives.
fn discovery_broker(mut conn net.Connection, captured chan CapturedPublish) ! {
	mut version := ProtocolVersion.v3_1_1
	for {
		p := read_packet_from(mut conn, version)!
		match p {
			Connect {
				version = p.options.version
				write_all(mut conn, Packet(ConnAck{}).encode(version)!)!
			}
			Publish {
				captured <- CapturedPublish{
					topic:   p.topic
					payload: p.payload.bytestr()
					qos:     p.qos
					retain:  p.retain
				}
				if p.qos == .at_least_once {
					write_all(mut conn, Packet(PubAck{
						packet_id: p.packet_id
					}).encode(version)!)!
				}
			}
			PingReq {
				write_all(mut conn, Packet(PingResp{}).encode(version)!)!
			}
			Disconnect {
				return
			}
			else {}
		}
	}
}

// Each mock broker accepts one client and can release its listener immediately.
fn accept_test_client(mut listener net.TcpListener) !&net.TcpConn {
	defer { listener.close() or {} }
	return listener.accept()
}

fn discovery_broker_loop(mut listener net.TcpListener, captured chan CapturedPublish) {
	mut conn := accept_test_client(mut listener) or { return }
	discovery_broker(mut conn, captured) or {}
	conn.close() or {}
}

// start_discovery_broker returns the bound loopback address.
fn start_discovery_broker(captured chan CapturedPublish) !string {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!.str()
	spawn discovery_broker_loop(mut listener, captured)
	return address
}

// receive_publish waits for the broker to capture one PUBLISH.
fn receive_publish(captured chan CapturedPublish) !CapturedPublish {
	select {
		p := <-captured {
			return p
		}
		5 * time.second {
			return error('mqtt: no publish received')
		}
	}
	return error('mqtt: no publish received')
}

fn test_publish_and_remove_discovery_retained() ! {
	captured := chan CapturedPublish{cap: 10}
	address := start_discovery_broker(captured)!
	mut client := dial_tcp(address, ClientOptions{
		connect: ConnectOptions{
			client_id:  'discovery-client'
			keep_alive: 30 * time.second
		}
	})!
	d := DiscoveryConfig{
		component:   .sensor
		object_id:   'temperature'
		node_id:     'node-1'
		name:        'Temperature'
		state_topic: 'home/node-1/temperature/state'
	}
	client.publish_discovery(d)!
	first := receive_publish(captured)!
	assert first.retain
	assert first.qos == .at_least_once
	assert first.topic == 'homeassistant/sensor/node-1/temperature/config'
	assert json2.decode[map[string]json2.Any](first.payload)!['name']!.str() == 'Temperature'
	client.remove_discovery(d)!
	second := receive_publish(captured)!
	assert second.retain
	assert second.qos == .at_least_once
	assert second.topic == first.topic
	assert second.payload == ''
	client.publish_state(d, '21.5')!
	third := receive_publish(captured)!
	assert third.topic == 'home/node-1/temperature/state'
	assert third.payload == '21.5'
	assert !third.retain
	client.disconnect()!
}

fn test_discovery_rejects_invalid_topic_segments() {
	for part in ['a/b', 'a+', '#', 'a\x00b'] {
		d := DiscoveryConfig{ object_id: part }
		d.payload() or {
			assert err.msg().contains('topic segment')
			continue
		}
		assert false
	}
}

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

fn expected_payload(text string) []u8 {
	// Only borrow static literals. The broker may retain them, and packet encoding only reads them.
	return unsafe { text.str.vbytes(text.len) }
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
	publisher.publish('plain/topic', expected_payload('zero'), .at_most_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'plain/topic'
	assert msg.payload == expected_payload('zero')
	sub.disconnect()!
	publisher.disconnect()!
}

// The broker processes packets from one publisher in order and uses one
// outbox per subscriber. Any unwanted delivery must precede this marker.
fn expect_next_topic(mut publisher Client, messages chan Publish, topic string) ! {
	publisher.publish(topic, []u8{}, .at_most_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == topic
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
	plus.subscribe_topics(['a/+/c', 'check/#'], .at_most_once)!
	hash.subscribe_topics(['a/#'], .at_most_once)!
	mut publisher := connect_plain(port, 'wild-pub')!
	publisher.publish('a/b/c', expected_payload('one'), .at_most_once, false)!
	assert receive_message(plus_messages, 5 * time.second)!.topic == 'a/b/c'
	assert receive_message(hash_messages, 5 * time.second)!.topic == 'a/b/c'
	// One level too deep for `+`, still matched by `#`.
	publisher.publish('a/b/c/d', expected_payload('two'), .at_most_once, false)!
	assert receive_message(hash_messages, 5 * time.second)!.topic == 'a/b/c/d'
	expect_next_topic(mut publisher, plus_messages, 'check/deep')!
	// `a/#` also matches the parent level itself.
	publisher.publish('a', expected_payload('three'), .at_most_once, false)!
	assert receive_message(hash_messages, 5 * time.second)!.topic == 'a'
	expect_next_topic(mut publisher, plus_messages, 'check/parent')!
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
	publisher.publish('$SYS/broker/uptime', expected_payload('42'), .at_most_once, false)!
	assert receive_message(sys_messages, 5 * time.second)!.topic == '$SYS/broker/uptime'
	expect_next_topic(mut publisher, hash_messages, 'check')!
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
	publisher.publish('retained/topic', expected_payload('kept'), .at_least_once, true)!
	stored := tb.broker.retained('retained/topic') or { panic('no retained message') }
	assert stored.payload == expected_payload('kept')
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'ret-sub', messages)!
	sub.subscribe_topics(['retained/#'], .at_least_once)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'retained/topic'
	assert msg.payload == expected_payload('kept')
	// A zero-length retained payload clears the stored message.
	publisher.publish('retained/topic', []u8{}, .at_least_once, true)!
	if _ := tb.broker.retained('retained/topic') {
		assert false, 'retained message was not cleared'
	}
	late_messages := chan Publish{cap: 16}
	mut late := connect_collector(port, 'ret-late', late_messages)!
	late.subscribe_topics(['retained/#'], .at_most_once)!
	// Publish on the subscribing connection so retained delivery finishes first.
	expect_next_topic(mut late, late_messages, 'retained/check')!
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
	sub.subscribe_topics(['unsub/topic', 'check'], .at_most_once)!
	publisher.publish('unsub/topic', expected_payload('before'), .at_most_once, false)!
	assert receive_message(messages, 5 * time.second)!.payload == expected_payload('before')
	sub.unsubscribe(['unsub/topic'])!
	publisher.publish('unsub/topic', expected_payload('after'), .at_most_once, false)!
	expect_next_topic(mut publisher, messages, 'check')!
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_v5_client() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	address := '127.0.0.1:${tb.broker.port()}'
	messages := chan Publish{cap: 16}
	mut sub := dial_tcp(address, ClientOptions{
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
	mut publisher := dial_tcp(address, ClientOptions{
		connect: ConnectOptions{
			client_id:  'v5-pub'
			version:    .v5_0
			keep_alive: 30 * time.second
		}
	})!
	ack := sub.subscribe([Subscription{ filter: 'v5/topic', qos: .at_least_once, no_local: true }])!
	assert ack.reason_codes == [u8(1)]
	sub.publish_string('v5/topic', 'local', .at_least_once, false)!
	publisher.publish('v5/topic', expected_payload('five'), .at_least_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'v5/topic'
	assert msg.payload == expected_payload('five')
	unsub := sub.unsubscribe(['v5/topic'])!
	assert unsub.packet_id > 0
	sub.disconnect()!
	publisher.disconnect()!
}

// raw_connect opens a TCP connection and completes a CONNECT handshake with
// the given options, returning the connection once CONNACK arrived.
fn raw_connect(address string, options ConnectOptions) !&net.TcpConn {
	mut conn := net.dial_tcp(address)!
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
	publisher.publish('qos1/topic', expected_payload('once'), .at_least_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'qos1/topic'
	assert msg.payload == expected_payload('once')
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
	publisher.publish('qos2/topic', expected_payload('exactly'), .exactly_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'qos2/topic'
	assert msg.payload == expected_payload('exactly')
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
	publisher.publish('downgrade/topic', expected_payload('low'), .exactly_once, false)!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'downgrade/topic'
	assert msg.payload == expected_payload('low')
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
	address := '127.0.0.1:${port}'
	messages := chan Publish{cap: 16}
	mut sub := connect_collector(port, 'will-sub', messages)!
	sub.subscribe_topics(['will/#'], .at_most_once)!
	mut conn := raw_connect(address, ConnectOptions{
		client_id:  'will-owner'
		keep_alive: 30 * time.second
		will:       Will{
			topic:   'will/topic'
			payload: expected_payload('gone')
			qos:     .at_most_once
		}
	})!
	// Close without DISCONNECT: the broker must publish the will.
	conn.close()!
	msg := receive_message(messages, 5 * time.second)!
	assert msg.topic == 'will/topic'
	assert msg.payload == expected_payload('gone')
	// A clean DISCONNECT discards the will.
	mut clean_conn := raw_connect(address, ConnectOptions{
		client_id: 'will-clean'
		will:      Will{
			topic:   'will/clean'
			payload: expected_payload('never')
		}
	})!
	write_all(mut clean_conn, Packet(Disconnect{}).encode(.v3_1_1)!)!
	// The broker finishes routing any will before closing the connection.
	// After EOF, a stray will would precede the marker in the subscriber's outbox.
	clean_conn.set_read_timeout(5 * time.second)
	mut buf := []u8{len: 1}
	closed := if _ := clean_conn.read(mut buf) { false } else { err is io.Eof }
	clean_conn.close()!
	assert closed, 'expected EOF after DISCONNECT'
	expect_next_topic(mut sub, messages, 'will/check')!
	sub.disconnect()!
}

fn test_broker_keep_alive_timeout() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	address := '127.0.0.1:${tb.broker.port()}'
	// Start before CONNECT so the broker cannot have started its timer earlier.
	watch := time.new_stopwatch()
	mut conn := raw_connect(address, ConnectOptions{
		client_id:  'idle-client'
		keep_alive: 1 * time.second
	})!
	// Wait for the broker to close the idle connection after 1.5 keep-alive
	// periods. A read timeout or an unexpected packet must fail the test.
	conn.set_read_timeout(4500 * time.millisecond)
	mut buf := []u8{len: 2}
	closed := if _ := conn.read(mut buf) { false } else { err is io.Eof }
	conn.close()!
	assert closed && watch.elapsed() >= 1500 * time.millisecond, 'expected EOF after the keep-alive grace period'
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
	publisher.publish('overlap/topic', expected_payload('one'), .at_least_once, false)!
	assert receive_message(messages, 5 * time.second)!.topic == 'overlap/topic'
	// Both filters match, but a client gets one delivery at the highest
	// granted QoS.
	expect_next_topic(mut publisher, messages, 'overlap/check')!
	sub.disconnect()!
	publisher.disconnect()!
}

fn test_broker_ping() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	address := '127.0.0.1:${tb.broker.port()}'
	mut conn := raw_connect(address, ConnectOptions{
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
	msg := Publish{ topic: 'test', payload: expected_payload('value') }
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

// topic_matches implements the subset of MQTT filter matching the test broker
// needs: exact names, `+` single levels and a trailing `#`.
fn topic_matches(filter string, topic string) bool {
	if filter == topic {
		return true
	}
	f_parts := filter.split('/')
	t_parts := topic.split('/')
	for i, part in f_parts {
		if part == '#' {
			return true
		}
		if i >= t_parts.len {
			return false
		}
		if part != '+' && part != t_parts[i] {
			return false
		}
	}
	return f_parts.len == t_parts.len
}

// deliver forwards a message to every matching subscription.
fn deliver(mut conn net.Connection, filters []string, p Publish, version ProtocolVersion) ! {
	for f in filters {
		if topic_matches(f, p.topic) {
			write_all(mut conn, Packet(Publish{
				topic:   p.topic
				payload: p.payload
			}).encode(version)!)!
		}
	}
}

// run_broker is a minimal single-connection MQTT broker for the tests: it
// answers the handshakes and echoes published messages to matching
// subscriptions on the same connection.
fn run_broker(mut conn net.Connection) ! {
	mut version := ProtocolVersion.v3_1_1
	mut filters := []string{}
	mut qos2 := map[u16]Publish{}
	for {
		p := read_packet_from(mut conn, version)!
		match p {
			Connect {
				version = p.options.version
				write_all(mut conn, Packet(ConnAck{}).encode(version)!)!
			}
			Subscribe {
				for s in p.subscriptions {
					filters << s.filter
				}
				write_all(mut conn, Packet(SubAck{
					packet_id:    p.packet_id
					reason_codes: p.subscriptions.map(u8(it.qos))
				}).encode(version)!)!
			}
			Unsubscribe {
				write_all(mut conn, Packet(UnsubAck{
					packet_id: p.packet_id
				}).encode(version)!)!
			}
			Publish {
				match p.qos {
					.at_most_once {
						deliver(mut conn, filters, p, version)!
					}
					.at_least_once {
						write_all(mut conn, Packet(PubAck{
							packet_id: p.packet_id
						}).encode(version)!)!
						deliver(mut conn, filters, p, version)!
					}
					.exactly_once {
						qos2[p.packet_id] = p
						write_all(mut conn, Packet(PubRec{
							packet_id: p.packet_id
						}).encode(version)!)!
					}
				}
			}
			PubRel {
				write_all(mut conn, Packet(PubComp{
					packet_id: p.packet_id
				}).encode(version)!)!
				if msg := qos2[p.packet_id] {
					qos2.delete(p.packet_id)
					deliver(mut conn, filters, msg, version)!
				}
			}
			PingReq {
				write_all(mut conn, Packet(PingResp{}).encode(version)!)!
			}
			Disconnect {
				return
			}
			else {}
		}
	}
}

fn broker_loop(mut listener net.TcpListener) {
	mut conn := accept_test_client(mut listener) or { return }
	run_broker(mut conn) or {}
	conn.close() or {}
}

// start_broker returns the bound loopback address.
fn start_broker() !string {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!.str()
	spawn broker_loop(mut listener)
	return address
}

fn test_client_publish_and_subscribe() ! {
	address := start_broker()!
	messages := chan Publish{cap: 10}
	mut client := dial_tcp(address, ClientOptions{
		connect:    ConnectOptions{
			client_id:  'test-client'
			keep_alive: 30 * time.second
		}
		on_message: fn [messages] (topic string, payload []u8) {
			messages <- Publish{
				topic:   topic
				payload: payload
			}
		}
	})!
	ack := client.subscribe_topics(['sensors/#'], .at_least_once)!
	assert ack.reason_codes == [u8(1)]
	client.publish_string('sensors/temp', '21.5', .at_least_once, false)!
	select {
		msg := <-messages {
			assert msg.topic == 'sensors/temp'
			assert msg.payload == expected_payload('21.5')
		}
		5 * time.second {
			assert false, 'no message received'
		}
	}
	client.disconnect()!
}

// disconnect must not free the file descriptor while the reader thread can still
// use it: the reader would take the bytes of the next connection that gets it.
fn test_disconnect_keeps_the_socket_until_the_reader_ends() ! {
	address := start_broker()!
	entered := chan bool{cap: 1}
	resume := chan bool{cap: 1}
	mut client := dial_tcp(address, ClientOptions{
		connect:    ConnectOptions{
			client_id:  'reader-client'
			keep_alive: 30 * time.second
		}
		on_message: fn [entered, resume] (topic string, payload []u8) {
			entered <- true
			_ := <-resume
		}
	})!
	client.subscribe_topics(['reader/topic'], .at_most_once)!
	client.publish_string('reader/topic', 'x', .at_most_once, false)!
	in_handler := <-entered
	assert in_handler
	// The reader thread is inside the message handler now.
	client.disconnect()!
	assert !client.is_connected()
	client.write_mu.lock()
	released_early := client.released
	client.write_mu.unlock()
	resume <- true
	reader_ended := <-client.reader_done
	assert reader_ended
	assert !released_early
	assert client.released
}

fn test_client_qos2_publish() ! {
	address := start_broker()!
	messages := chan Publish{cap: 10}
	mut client := dial_tcp(address, ClientOptions{
		connect:    ConnectOptions{
			client_id:  'qos2-client'
			keep_alive: 30 * time.second
		}
		on_message: fn [messages] (topic string, payload []u8) {
			messages <- Publish{
				topic:   topic
				payload: payload
			}
		}
	})!
	client.subscribe_topics(['qos2/topic'], .exactly_once)!
	client.publish_string('qos2/topic', 'once', .exactly_once, false)!
	select {
		msg := <-messages {
			assert msg.topic == 'qos2/topic'
			assert msg.payload == expected_payload('once')
		}
		5 * time.second {
			assert false, 'no message received'
		}
	}
	client.disconnect()!
}

fn test_client_v5_session() ! {
	address := start_broker()!
	mut client := dial_tcp(address, ClientOptions{
		connect: ConnectOptions{
			client_id:  'v5-client'
			version:    .v5_0
			keep_alive: 30 * time.second
		}
	})!
	ack := client.subscribe_topics(['a/b'], .at_most_once)!
	assert ack.reason_codes == [u8(0)]
	client.publish('a/b', [u8(1), 2, 3], .at_most_once, false)!
	client.disconnect()!
}

fn test_ack_type_and_disconnect_cleanup() ! {
	address := start_broker()!
	events := chan bool{cap: 2}
	mut client := dial_tcp(address,
		on_disconnect: fn [events] (reason ?IError) {
			events.try_push(true)
		}
	)!
	ch := chan Ack{cap: 1}
	id := client.allocate_pending(ch)!
	client.route_ack(Packet(PubAck{ packet_id: id }))
	if _ := client.wait_ack(ch, .suback) {
		assert false, 'accepted PUBACK as SUBACK'
	}
	client.handle_packet(Packet(Disconnect{}))!
	assert !client.is_connected()
	assert client.pending.len == 0
	assert ch.len == 1
	closed := <-ch
	assert closed.closed
	client.disconnect()!
	assert events.len == 1
}

fn test_variable_int_roundtrip() {
	for n in [u32(0), 127, 128, 16383, 16384, 2097151, 2097152, 268435455] {
		encoded := encode_variable_int(n)
		mut r := new_packet_reader(encoded)
		decoded := r.read_variable_int() or { panic(err) }
		assert decoded == n, '${n}'
		assert r.remaining() == 0
	}
}

fn test_golden_connect_v311() {
	p := Packet(Connect{
		options: ConnectOptions{
			client_id:  'test'
			keep_alive: 60 * time.second
		}
	})
	got := p.encode(.v3_1_1) or { panic(err) }
	expected := [u8(0x10), 0x10, 0x00, 0x04, 0x4d, 0x51, 0x54, 0x54, 0x04, 0x02, 0x00, 0x3c, 0x00,
		0x04, 0x74, 0x65, 0x73, 0x74]
	assert got == expected
	decoded := decode(got) or { panic(err) }
	connect := decoded as Connect
	assert connect.options.client_id == 'test'
	assert connect.options.keep_alive == 60 * time.second
	assert connect.options.clean_start
}

fn test_connect_with_credentials_and_will() {
	will_payload := [u8(`o`), `f`, `f`, `l`, `i`, `n`, `e`]
	options := ConnectOptions{
		client_id:      'dev-1'
		version:        .v5_0
		clean_start:    false
		keep_alive:     30 * time.second
		username:       'user'
		password:       'secret'
		session_expiry: 120 * time.second
		will:           Will{
			topic:   'devices/dev-1/status'
			payload: will_payload
			qos:     .at_least_once
			retain:  true
			delay:   5 * time.second
		}
		properties:     [user_property('source', 'test')]
	}
	got := Packet(Connect{
		options: options
	}).encode(.v5_0) or { panic(err) }
	decoded := decode(got) or { panic(err) }
	connect := decoded as Connect
	assert connect.options.client_id == 'dev-1'
	assert connect.options.version == .v5_0
	assert !connect.options.clean_start
	assert connect.options.username == 'user'
	assert connect.options.password == 'secret'
	assert connect.options.session_expiry == 120 * time.second
	assert decoded.encode(.v5_0)! == got
	assert connect.options.properties.len == 2
	assert connect.options.properties.any(it.id == .user_property)
	assert connect.options.properties.any(it.id == .session_expiry_interval)
	will := connect.options.will or { panic('missing will') }
	assert will.topic == 'devices/dev-1/status'
	assert will.payload == will_payload
	assert will.qos == .at_least_once
	assert will.retain
	assert will.delay == 5 * time.second
}

fn test_connect_password_requires_username() {
	// MQTT-3.1.2-22 (v3.1.1 only): the password flag must be 0 when the username flag is 0.
	mut body := []u8{}
	body << encode_utf8_string('MQTT')!
	body << u8(4)
	body << u8(0x40) // password flag only
	body << u16_bytes(60)
	body << encode_utf8_string('cid')!
	body << encode_binary('pw')!
	if _ := decode(frame(.connect, 0, body)) {
		assert false, 'decoded CONNECT with password but no username'
	}
	if _ := Packet(Connect{
		options: ConnectOptions{
			client_id: 'cid'
			password:  'pw'
		}
	}).encode(.v3_1_1) {
		assert false, 'encoded CONNECT with password but no username'
	}
}

fn test_connect_v5_password_without_username_roundtrip() {
	// MQTT 5.0 3.1.2.9 allows a password without a username (token auth).
	got := Packet(Connect{
		options: ConnectOptions{
			client_id: 'cid'
			version:   .v5_0
			password:  'token'
		}
	}).encode(.v5_0)!
	decoded := decode(got)!
	connect := decoded as Connect
	assert connect.options.version == .v5_0
	assert connect.options.username == ''
	assert connect.options.password == 'token'
	assert decoded.encode(.v5_0)! == got
	// The raw v5 flag combination (password without username) is accepted too.
	mut body := []u8{}
	body << encode_utf8_string('MQTT')!
	body << u8(5)
	body << u8(0x40) // password flag only
	body << u16_bytes(60)
	body << u8(0) // empty properties
	body << encode_utf8_string('cid')!
	body << encode_binary('pw')!
	raw := decode(frame(.connect, 0, body))! as Connect
	assert raw.options.username == ''
	assert raw.options.password == 'pw'
}

fn test_publish_roundtrip() {
	payload := [u8(`2`), `1`, `.`, `5`]
	for qos in [QoS.at_most_once, .at_least_once, .exactly_once] {
		p := Packet(Publish{
			topic:     'sensors/temperature'
			payload:   payload
			qos:       qos
			packet_id: if qos == .at_most_once { u16(0) } else { u16(7) }
			retain:    true
		})
		got := p.encode(.v3_1_1) or { panic(err) }
		decoded := decode(got) or { panic(err) }
		msg := decoded as Publish
		assert msg.topic == 'sensors/temperature'
		assert msg.payload == payload
		assert msg.qos == qos
		assert msg.retain
		assert msg.packet_id == if qos == .at_most_once { u16(0) } else { u16(7) }
	}
}

fn test_publish_v5_properties() {
	p := Packet(Publish{
		topic:      'a/b'
		payload:    [u8(0), 1, 2]
		qos:        .at_least_once
		packet_id:  3
		properties: [user_property('k', 'v'), subscription_identifier_property(9)]
	})
	got := p.encode(.v5_0) or { panic(err) }
	decoded := decode_with_version(got, .v5_0) or { panic(err) }
	msg := decoded as Publish
	assert msg.payload == [u8(0), 1, 2]
	assert msg.properties.len == 2
	assert msg.properties[0].id == .user_property
	assert msg.properties[1].id == .subscription_identifier
	assert msg.properties[1].value as u32 == 9
}

fn test_qos_ack_roundtrip() {
	acks := [Packet(PubAck{
		packet_id: 4
	}), Packet(PubRec{
		packet_id: 5
	}), Packet(PubRel{
		packet_id: 6
	}), Packet(PubComp{
		packet_id: 7
	})]
	expected_ids := [u16(4), 5, 6, 7]
	for i, ack in acks {
		got := ack.encode(.v3_1_1) or { panic(err) }
		decoded := decode(got) or { panic(err) }
		assert decoded.packet_type() == ack.packet_type()
		id := match decoded {
			PubAck { decoded.packet_id }
			PubRec { decoded.packet_id }
			PubRel { decoded.packet_id }
			PubComp { decoded.packet_id }
			else { u16(0) }
		}
		assert id == expected_ids[i]
	}
}

fn test_qos_ack_v5_reason_code() {
	p := Packet(PubAck{
		packet_id:   4
		reason_code: 0x10
		properties:  [user_property('why', 'no matching subscribers')]
	})
	got := p.encode(.v5_0) or { panic(err) }
	decoded := decode_with_version(got, .v5_0) or { panic(err) }
	ack := decoded as PubAck
	assert ack.packet_id == 4
	assert ack.reason_code == 0x10
	assert ack.properties.len == 1
}

fn test_subscribe_and_suback() {
	sub := Packet(Subscribe{
		packet_id:     11
		subscriptions: [
			Subscription{
				filter: 'building/+/temperature'
				qos:    .exactly_once
			},
			Subscription{
				filter:              'alarm/#'
				qos:                 .at_least_once
				no_local:            true
				retain_as_published: true
				retain_handling:     2
			},
		]
	})
	if _ := sub.encode(.v3_1_1) {
		assert false, 'MQTT 3.1.1 must reject MQTT 5 subscription flags'
	}
	got := sub.encode(.v5_0)!
	decoded := decode_with_version(got, .v5_0)!
	s := decoded as Subscribe
	assert s.packet_id == 11
	assert s.subscriptions.len == 2
	assert s.subscriptions[0].filter == 'building/+/temperature'
	assert s.subscriptions[0].qos == .exactly_once
	assert s.subscriptions[1].no_local
	assert s.subscriptions[1].retain_as_published
	assert s.subscriptions[1].retain_handling == 2

	ack := Packet(SubAck{
		packet_id:    11
		reason_codes: [u8(2), 0x80]
	})
	ack_bytes := ack.encode(.v3_1_1) or { panic(err) }
	ack_decoded := decode(ack_bytes) or { panic(err) }
	sa := ack_decoded as SubAck
	assert sa.packet_id == 11
	assert sa.reason_codes == [u8(2), 0x80]
}

fn test_unsubscribe_and_unsuback() {
	unsub := Packet(Unsubscribe{
		packet_id: 12
		filters:   ['a/b', 'c/#']
	})
	got := unsub.encode(.v3_1_1) or { panic(err) }
	decoded := decode(got) or { panic(err) }
	u := decoded as Unsubscribe
	assert u.packet_id == 12
	assert u.filters == ['a/b', 'c/#']

	ack := Packet(UnsubAck{
		packet_id:    12
		reason_codes: [u8(0), 0x11]
	})
	ack_bytes := ack.encode(.v5_0) or { panic(err) }
	ack_decoded := decode_with_version(ack_bytes, .v5_0) or { panic(err) }
	ua := ack_decoded as UnsubAck
	assert ua.packet_id == 12
	assert ua.reason_codes == [u8(0), 0x11]
}

fn test_ping_and_disconnect() {
	ping := Packet(PingReq{}).encode(.v3_1_1) or { panic(err) }
	assert ping == [u8(0xc0), 0x00]
	assert decode([u8(0xd0), 0x00]) or { panic(err) } is PingResp

	disconnect := Packet(Disconnect{
		reason_code: 0x8e
		properties:  [user_property('k', 'v')]
	}).encode(.v5_0) or { panic(err) }
	decoded := decode_with_version(disconnect, .v5_0) or { panic(err) }
	d := decoded as Disconnect
	assert d.reason_code == 0x8e
	assert d.properties.len == 1
}

fn decode_error(data []u8) string {
	decode(data) or { return err.msg() }
	return 'no error'
}

fn test_malformed_packets_are_rejected() {
	// A CONNECT header that promises more bytes than are present.
	assert decode_error([u8(0x10), 0x05, 0x00]) != 'no error'
	// Packet type 0 does not exist.
	assert decode_error([u8(0x00), 0x00]) != 'no error'
	// PINGREQ with a payload.
	assert decode_error([u8(0xc0), 0x01, 0x00]) != 'no error'
	// PUBREL with the wrong reserved flags.
	assert decode_error([u8(0x60), 0x02, 0x00, 0x01]) != 'no error'
	// A PUBLISH topic that is not valid UTF-8.
	assert decode_error([u8(0x30), 0x06, 0x00, 0x02, 0xff, 0xfe, 0x68, 0x69]) != 'no error'
	// A PUBLISH topic containing U+0000.
	assert decode_error([u8(0x30), 0x06, 0x00, 0x02, 0x00, 0x61, 0x68, 0x69]) != 'no error'
}

fn test_remaining_length_must_match() {
	// PINGREQ declares two remaining bytes but carries none.
	assert decode_error([u8(0xc0), 0x02]) != 'no error'
	// A truncated variable byte integer (continuation bit set on the last byte).
	assert decode_error([u8(0x30), 0x80]) != 'no error'
}

fn test_binary_property_roundtrip_and_invalid_types() ! {
	raw := [u8(0), 0xff, 1].bytestr()
	props := [Property{ id: .correlation_data, value: PropertyValue(raw) }]
	mut r := new_packet_reader(encode_properties(props)!)
	decoded := decode_properties(mut r)!
	assert decoded[0].value as string == raw
	if _ := encode_properties([Property{ id: .server_keep_alive, value: PropertyValue(raw) }]) {
		assert false, 'accepted wrong wire type'
	}
	if _ := Packet(Publish{ topic: 'x'.repeat(65536) }).encode(.v3_1_1) {
		assert false, 'wrapped string length'
	}
	if _ := decode([u8(0x82), 6, 0, 1, 0, 1, 97, 4]) {
		assert false, 'accepted MQTT 5 subscription options under 3.1.1'
	}
}

fn test_broker_accept_delay_is_bounded() {
	mut delay := time.Duration(0)
	for _ in 0 .. 20 {
		next := accept_backoff(delay)
		assert next > 0 && next >= delay && next <= 200 * time.millisecond
		delay = next
	}
	assert delay == 200 * time.millisecond
}

fn test_failed_pubrec_releases_delivery_without_pubrel() ! {
	mut b := new_broker(address: '127.0.0.1:0')!
	defer { b.stop() }
	session := open_test_session(mut b, 'subscriber')!
	b.deliver_to(session.client_id, session.generation, Publish{ topic: 'x' }, .exactly_once, false)
	assert session.outgoing.len == 1
	id := session.outgoing.keys()[0]
	b.handle_pubrec(session.client_id, session.generation, PubRec{ packet_id: id, reason_code: 0x80 })
	assert session.outgoing.len == 0
	assert session.outbox.len == 1
}

fn test_server_keep_alive_overrides_connect() {
	opts := ClientOptions{ connect: ConnectOptions{ keep_alive: 60 * time.second } }
	assert negotiated_ping_interval(opts, ConnAck{}) == 30 * time.second
	explicit := ClientOptions{ ...opts, ping_interval: 60 * time.second }
	assert negotiated_ping_interval(explicit, ConnAck{}) == 60 * time.second
	for seconds in [u16(0), 1, 4, 120] {
		ack := ConnAck{ properties: [Property{ id: .server_keep_alive, value: seconds }] }
		assert negotiated_ping_interval(opts, ack) == time.Duration(seconds) * time.second / 2
	}
}

fn test_connect_level_bounds() {
	full := [u8(0x10), 0x07, 0x00, 0x04, `M`, `Q`, `T`, `T`, 0x04]
	for n in 0 .. 2 {
		connect_level(full[..n]) or {
			assert err == err_bad_packet_type, 'len ${n}: ${err}'
			continue
		}
		assert false, 'len ${n}: expected err_bad_packet_type'
	}
	for n in 2 .. full.len {
		connect_level(full[..n]) or {
			assert err == err_short_packet, 'len ${n}: ${err}'
			continue
		}
		assert false, 'len ${n}: expected err_short_packet'
	}
	level := connect_level(full) or { panic(err.msg()) }
	assert level == 4

	short_frames := [
		[u8(0x10), 0x06, 0x00, 0x04, `M`, `Q`, `T`, `T`],
		[u8(0x10), 0x86, 0x00, 0x00, 0x04, `M`, `Q`, `T`, `T`],
	]
	for raw in short_frames {
		connect_level(raw) or {
			assert err == err_short_packet
			continue
		}
		assert false, 'len ${raw.len}: expected err_short_packet'
	}
	multi_ok := [u8(0x10), 0x87, 0x00, 0x00, 0x04, `M`, `Q`, `T`, `T`, 0x05]
	multi_level := connect_level(multi_ok) or { panic(err.msg()) }
	assert multi_level == 5
}

fn test_broker_rejects_short_connect_frame() ! {
	mut tb := start_broker_for_test()!
	defer {
		tb.stop()
	}
	port := tb.broker.port()
	mut raw := net.dial_tcp('127.0.0.1:${port}')!
	raw.set_read_timeout(2 * time.second)
	raw.write([u8(0x10), 0x06, 0x00, 0x04, `M`, `Q`, `T`, `T`])!
	mut buf := []u8{len: 16}
	closed := if _ := raw.read(mut buf) { false } else { err is io.Eof }
	raw.close()!
	assert closed, 'expected EOF after 8-byte CONNECT frame'
	mut client := connect_plain(port, 'after-short-connect')!
	client.disconnect()!
}
