module sn

import net
import time

// MessageLog collects messages delivered to the handler. It is a pointer so
// the closure sees appends made through it.
struct MessageLog {
mut:
	messages []string
}

// bound_address returns the host:port a UDP socket is bound to.
fn bound_address(conn &net.UdpConn) string {
	return net.addr_from_socket_handle(conn.sock.handle).str()
}

fn split_host_port(address string) (string, int) {
	parts := address.split(':')
	return parts[0], parts[1].int()
}

fn gateway_send(mut gw net.UdpConn, to net.Addr, msg Message) ! {
	data := msg.encode()!
	gw.write_to(to, data)!
}

// run_gateway answers one scripted client session on the loopback interface.
// Each numbered reply follows a stale acknowledgment with another ID.
// The gateway also pushes a QoS 1 PUBLISH to the client before answering PINGREQ, which
// exercises the client's message handler.
fn run_gateway(mut gw net.UdpConn, topic_id u16) {
	mut normal_unsubscribed := false
	for _ in 0 .. 32 {
		mut buf := []u8{len: 2048}
		n, from := gw.read(mut buf) or { return }
		msg := decode(buf[..n]) or { continue }
		match msg {
			SearchGw {
				gateway_send(mut gw, from, Message(GwInfo{
					gw_id: 1
				})) or { return }
			}
			Connect {
				gateway_send(mut gw, from, Message(ConnAck{
					return_code: .accepted
				})) or { return }
			}
			Register {
				gateway_send(mut gw, from, Message(RegAck{
					topic_id:    topic_id
					msg_id:      msg.msg_id + 1
					return_code: .rejected_congestion
				})) or { return }
				gateway_send(mut gw, from, Message(RegAck{
					topic_id:    topic_id
					msg_id:      msg.msg_id
					return_code: .accepted
				})) or { return }
			}
			Subscribe {
				gateway_send(mut gw, from, Message(SubAck{
					flags:       Flags{
						qos: msg.flags.qos
					}
					topic_id:    topic_id
					msg_id:      msg.msg_id + 1
					return_code: .rejected_congestion
				})) or { return }
				gateway_send(mut gw, from, Message(SubAck{
					flags:       Flags{
						qos: msg.flags.qos
					}
					topic_id:    topic_id
					msg_id:      msg.msg_id
					return_code: .accepted
				})) or { return }
			}
			Publish {
				if msg.flags.qos == .at_least_once {
					gateway_send(mut gw, from, Message(PubAck{
						topic_id:    msg.topic_id
						msg_id:      msg.msg_id + 1
						return_code: .rejected_congestion
					})) or { return }
					gateway_send(mut gw, from, Message(PubAck{
						topic_id:    msg.topic_id
						msg_id:      msg.msg_id
						return_code: .accepted
					})) or { return }
				} else if msg.flags.qos == .exactly_once {
					for id in [msg.msg_id + 1, msg.msg_id] {
						gateway_send(mut gw, from, Message(PubRec{
							msg_id: id
						})) or { return }
					}
				}
			}
			PubRel {
				for id in [msg.msg_id + 1, msg.msg_id] {
					gateway_send(mut gw, from, Message(PubComp{
						msg_id: id
					})) or { return }
				}
			}
			PingReq {
				gateway_send(mut gw, from, Message(Publish{
					flags:    Flags{
						qos:           .at_least_once
						topic_id_type: .normal
					}
					topic_id: topic_id
					msg_id:   99
					data:     'hello'.bytes()
				})) or { return }
				gateway_send(mut gw, from, Message(PingResp{})) or { return }
			}
			PubAck {}
			Unsubscribe {
				if !normal_unsubscribed {
					normal_unsubscribed = true
					if msg.flags.topic_id_type != .normal || msg.topic_name != 'test/topic' {
						return
					}
				} else if msg.flags.topic_id_type != .predefined || msg.topic_id != topic_id {
					return
				}
				gateway_send(mut gw, from, Message(UnsubAck{
					msg_id: msg.msg_id + 1
				})) or { return }
				gateway_send(mut gw, from, Message(UnsubAck{
					msg_id: msg.msg_id
				})) or { return }
			}
			Disconnect {
				return
			}
			else {}
		}
	}
}

fn test_client_against_fake_gateway() {
	mut gw := net.listen_udp('127.0.0.1:0')!
	gw.set_read_timeout(10 * time.second)
	address := bound_address(gw)
	host, port := split_host_port(address)
	spawn run_gateway(mut gw, u16(42))
	mut client := new_client(ClientOptions{
		gateway:        host
		port:           port
		timeout:        5 * time.second
		search_timeout: 2 * time.second
	})!
	discovered := client.discover_gateway()!
	assert discovered == address, '${discovered} != ${address}'
	client.connect('test-client', true, 30 * time.second)!
	assert client.is_connected()
	mut log := &MessageLog{}
	client.set_message_handler(fn [mut log] (p Publish) {
		log.messages << p.data.bytestr()
	})
	topic_id := client.register('test/topic')!
	assert topic_id == 42
	sub_topic_id := client.subscribe('test/topic', .at_least_once)!
	assert sub_topic_id == 42
	client.publish(topic_id, 'payload'.bytes(), .at_least_once, false)!
	client.publish(topic_id, 'payload'.bytes(), .exactly_once, false)!
	client.ping()!
	client.unsubscribe_topic('test/topic')!
	client.unsubscribe(topic_id)!
	client.disconnect()!
	assert !client.is_connected()
	client.close()!
	assert log.messages == ['hello'], '${log.messages}'
}
