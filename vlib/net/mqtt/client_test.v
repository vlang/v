module mqtt

import net
import time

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
	mut conn := listener.accept() or { return }
	run_broker(mut conn) or {}
	conn.close() or {}
}

// start_broker listens on an ephemeral port and returns it.
fn start_broker() !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.str().all_after_last(':').int()
	spawn broker_loop(mut listener)
	return port
}

fn test_client_publish_and_subscribe() ! {
	port := start_broker()!
	messages := chan Publish{cap: 10}
	mut client := dial_tcp('127.0.0.1:${port}', ClientOptions{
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
			assert msg.payload == '21.5'.bytes()
		}
		5 * time.second {
			assert false, 'no message received'
		}
	}
	client.disconnect()!
}

fn test_client_qos2_publish() ! {
	port := start_broker()!
	messages := chan Publish{cap: 10}
	mut client := dial_tcp('127.0.0.1:${port}', ClientOptions{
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
			assert msg.payload == 'once'.bytes()
		}
		5 * time.second {
			assert false, 'no message received'
		}
	}
	client.disconnect()!
}

fn test_client_v5_session() ! {
	port := start_broker()!
	mut client := dial_tcp('127.0.0.1:${port}', ClientOptions{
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
	port := start_broker()!
	events := chan bool{cap: 2}
	mut client := dial_tcp('127.0.0.1:${port}',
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
