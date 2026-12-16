module mqtt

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

fn discovery_broker_loop(mut listener net.TcpListener, captured chan CapturedPublish) {
	mut conn := listener.accept() or { return }
	discovery_broker(mut conn, captured) or {}
	conn.close() or {}
}

// start_discovery_broker listens on an ephemeral port and returns it.
fn start_discovery_broker(captured chan CapturedPublish) !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.str().all_after_last(':').int()
	spawn discovery_broker_loop(mut listener, captured)
	return port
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
	port := start_discovery_broker(captured)!
	mut client := dial_tcp('127.0.0.1:${port}', ClientOptions{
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
