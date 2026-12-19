module sn

import net
import time

fn sn_literal_bytes(text string) []u8 {
	// Only borrow static literals. The encoder copies the bytes into the message.
	return unsafe { text.str.vbytes(text.len) }
}

// MessageLog collects messages delivered to the handler. It is a pointer so
// the closure sees appends made through it.
struct MessageLog {
mut:
	messages []string
}

// bound_address returns the host:port a UDP socket is bound to.
fn bound_address(conn &net.UdpConn) string {
	return net.addr_from_socket_handle(conn.sock.handle) or { panic(err) }.str()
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
	payload := sn_literal_bytes('payload')
	client.publish(topic_id, payload, .at_least_once, false)!
	client.publish(topic_id, payload, .exactly_once, false)!
	client.ping()!
	client.unsubscribe_topic('test/topic')!
	client.unsubscribe(topic_id)!
	client.disconnect()!
	assert !client.is_connected()
	client.close()!
	assert log.messages == ['hello'], '${log.messages}'
}

fn decode_fails(data []u8) bool {
	decode(data) or { return true }
	return false
}

fn length_fails(data []u8) bool {
	decode_length(data) or { return true }
	return false
}

fn flags_fail(b u8) bool {
	decode_flags(b) or { return true }
	return false
}

fn short_topic_fails(name string) bool {
	short_topic_id(name) or { return true }
	return false
}

// roundtrip checks that m encodes to expected and that expected decodes back
// to the same bytes.
fn roundtrip(m Message, expected []u8) {
	got := m.encode() or { panic(err) }
	assert got == expected, '${m.msg_type()}: got ${got} expected ${expected}'
	decoded := decode(expected) or { panic(err) }
	assert decoded.msg_type() == m.msg_type()
	reencoded := decoded.encode() or { panic(err) }
	assert reencoded == expected, '${m.msg_type()}: re-encoded ${reencoded}'
}

fn test_advertise() {
	roundtrip(Message(Advertise{
		gw_id:    1
		duration: 300
	}), [u8(0x05), 0x00, 0x01, 0x01, 0x2c])
}

fn test_searchgw() {
	roundtrip(Message(SearchGw{
		radius: 1
	}), [u8(0x03), 0x01, 0x01])
}

fn test_gwinfo() {
	roundtrip(Message(GwInfo{
		gw_id:  1
		gw_add: [u8(0x7f), 0x00, 0x00, 0x01]
	}), [u8(0x07), 0x02, 0x01, 0x7f, 0x00, 0x00, 0x01])
	roundtrip(Message(GwInfo{
		gw_id: 2
	}), [u8(0x03), 0x02, 0x02])
}

fn test_connect() {
	roundtrip(Message(Connect{
		flags:       Flags{
			clean_session: true
		}
		protocol_id: 1
		duration:    60
		client_id:   'v1'
	}), [u8(0x08), 0x04, 0x04, 0x01, 0x00, 0x3c, 0x76, 0x31])
}

fn test_connack() {
	roundtrip(Message(ConnAck{
		return_code: .accepted
	}), [u8(0x03), 0x05, 0x00])
}

fn test_willtopicreq() {
	roundtrip(Message(WillTopicReq{}), [u8(0x02), 0x06])
}

fn test_willtopic() {
	roundtrip(Message(WillTopic{
		flags: Flags{
			qos:    .at_least_once
			retain: true
		}
		topic: 'a'
	}), [u8(0x04), 0x07, 0x30, 0x61])
	roundtrip(Message(WillTopic{}), [u8(0x02), 0x07])
}

fn test_willmsgreq() {
	roundtrip(Message(WillMsgReq{}), [u8(0x02), 0x08])
}

fn test_willmsg() {
	roundtrip(Message(WillMsg{
		message: sn_literal_bytes('bye')
	}), [u8(0x05), 0x09, 0x62, 0x79, 0x65])
}

fn test_register() {
	roundtrip(Message(Register{
		topic_id:   10
		msg_id:     2
		topic_name: 't'
	}), [u8(0x07), 0x0a, 0x00, 0x0a, 0x00, 0x02, 0x74])
}

fn test_regack() {
	roundtrip(Message(RegAck{
		topic_id:    10
		msg_id:      2
		return_code: .accepted
	}), [u8(0x07), 0x0b, 0x00, 0x0a, 0x00, 0x02, 0x00])
}

fn test_publish() {
	roundtrip(Message(Publish{
		flags:    Flags{
			qos:           .at_least_once
			retain:        true
			topic_id_type: .short
		}
		topic_id: 0x6162
		msg_id:   3
		data:     sn_literal_bytes('hi')
	}), [u8(0x09), 0x0c, 0x32, 0x61, 0x62, 0x00, 0x03, 0x68, 0x69])
}

fn test_puback() {
	roundtrip(Message(PubAck{
		topic_id:    10
		msg_id:      3
		return_code: .accepted
	}), [u8(0x07), 0x0d, 0x00, 0x0a, 0x00, 0x03, 0x00])
}

fn test_pubcomp() {
	roundtrip(Message(PubComp{
		msg_id: 3
	}), [u8(0x04), 0x0e, 0x00, 0x03])
}

fn test_pubrec() {
	roundtrip(Message(PubRec{
		msg_id: 3
	}), [u8(0x04), 0x0f, 0x00, 0x03])
}

fn test_pubrel() {
	roundtrip(Message(PubRel{
		msg_id: 3
	}), [u8(0x04), 0x10, 0x00, 0x03])
}

fn test_subscribe() {
	roundtrip(Message(Subscribe{
		flags:      Flags{
			qos:           .at_least_once
			topic_id_type: .normal
		}
		msg_id:     4
		topic_name: 'x'
	}), [u8(0x06), 0x12, 0x20, 0x00, 0x04, 0x78])
	roundtrip(Message(Subscribe{
		flags:    Flags{
			topic_id_type: .predefined
		}
		msg_id:   4
		topic_id: 10
	}), [u8(0x07), 0x12, 0x01, 0x00, 0x04, 0x00, 0x0a])
}

fn test_suback() {
	roundtrip(Message(SubAck{
		flags:       Flags{
			qos: .at_least_once
		}
		topic_id:    10
		msg_id:      4
		return_code: .accepted
	}), [u8(0x08), 0x13, 0x20, 0x00, 0x0a, 0x00, 0x04, 0x00])
}

fn test_unsubscribe() {
	roundtrip(Message(Unsubscribe{
		flags:    Flags{
			topic_id_type: .predefined
		}
		msg_id:   5
		topic_id: 10
	}), [u8(0x07), 0x14, 0x01, 0x00, 0x05, 0x00, 0x0a])
}

fn test_unsuback() {
	roundtrip(Message(UnsubAck{
		msg_id: 5
	}), [u8(0x04), 0x15, 0x00, 0x05])
}

fn test_pingreq() {
	roundtrip(Message(PingReq{}), [u8(0x02), 0x16])
	roundtrip(Message(PingReq{
		client_id: 'v1'
	}), [u8(0x04), 0x16, 0x76, 0x31])
}

fn test_pingresp() {
	roundtrip(Message(PingResp{}), [u8(0x02), 0x17])
}

fn test_disconnect() {
	roundtrip(Message(Disconnect{}), [u8(0x02), 0x18])
	roundtrip(Message(Disconnect{
		duration: 10
	}), [u8(0x04), 0x18, 0x00, 0x0a])
}

fn test_willtopicupd() {
	roundtrip(Message(WillTopicUpd{
		topic: 'a'
	}), [u8(0x04), 0x1a, 0x00, 0x61])
	roundtrip(Message(WillTopicUpd{}), [u8(0x02), 0x1a])
}

fn test_willtopicresp() {
	roundtrip(Message(WillTopicResp{
		return_code: .accepted
	}), [u8(0x03), 0x1b, 0x00])
}

fn test_willmsgupd() {
	roundtrip(Message(WillMsgUpd{
		message: sn_literal_bytes('b')
	}), [u8(0x03), 0x1c, 0x62])
}

fn test_willmsgresp() {
	roundtrip(Message(WillMsgResp{
		return_code: .accepted
	}), [u8(0x03), 0x1d, 0x00])
}

fn test_multi_byte_length() {
	payload := []u8{len: 300, init: `a`}
	msg := Message(WillMsg{
		message: payload
	})
	data := msg.encode() or { panic(err) }
	// 3 length octets + type + 300 payload octets.
	assert data.len == 304
	assert data[..4] == [u8(0x01), 0x01, 0x30, 0x09]
	total, size := decode_length(data) or { panic(err) }
	assert total == 304
	assert size == 3
	decoded := decode(data) or { panic(err) }
	assert (decoded as WillMsg).message == payload

	ping := Message(PingReq{
		client_id: 'x'.repeat(300)
	})
	ping_data := ping.encode() or { panic(err) }
	assert ping_data[..4] == [u8(0x01), 0x01, 0x30, 0x16]
	decoded_ping := decode(ping_data) or { panic(err) }
	assert (decoded_ping as PingReq).client_id.len == 300
}

fn test_length_helpers() {
	assert encode_length(1) == [u8(0x01)]
	assert encode_length(255) == [u8(0xff)]
	assert encode_length(256) == [u8(0x01), 0x01, 0x00]
	assert encode_length(65535) == [u8(0x01), 0xff, 0xff]
	total, size := decode_length([u8(0x02), 0x16]) or { panic(err) }
	assert total == 2
	assert size == 1
	total3, size3 := decode_length([u8(0x01), 0x01, 0x00]) or { panic(err) }
	assert total3 == 256
	assert size3 == 3
	assert length_fails([]u8{})
	assert length_fails([u8(0x01), 0x01])
	assert length_fails([u8(0x01)])
	assert length_fails([u8(0x00)])
}

fn test_flags_packing() {
	f := Flags{
		dup:           true
		qos:           .at_least_once
		retain:        true
		will:          true
		clean_session: true
		topic_id_type: .short
	}
	// 0x80 dup | 0x20 qos 1 | 0x10 retain | 0x08 will | 0x04 clean | 0x02 short
	assert f.encode() == 0xbe
	decoded := decode_flags(0xbe) or { panic(err) }
	assert decoded.dup
	assert decoded.qos == .at_least_once
	assert !decoded.qos_minus_one
	assert decoded.retain
	assert decoded.will
	assert decoded.clean_session
	assert decoded.topic_id_type == .short
}

fn test_flags_qos_minus_one() {
	f := Flags{
		qos_minus_one: true
	}
	assert f.encode() == 0x60
	decoded := decode_flags(0x60) or { panic(err) }
	assert decoded.qos_minus_one
	decoded2 := decode_flags(0x40) or { panic(err) }
	assert decoded2.qos == .exactly_once
	// Topic id type 3 is reserved.
	assert flags_fail(0x03)
}

fn test_topic_id_types() {
	roundtrip(Message(Subscribe{
		flags:      Flags{
			topic_id_type: .short
		}
		msg_id:     6
		topic_name: 'ab'
	}), [u8(0x07), 0x12, 0x02, 0x00, 0x06, 0x61, 0x62])

	id := short_topic_id('ab') or { panic(err) }
	assert id == 0x6162
	assert short_topic_name(id) == 'ab'
	assert short_topic_fails('abc')
}

fn test_publish_qos_minus_one() {
	// QoS -1 is encoded as the two QoS bits 11.
	roundtrip(Message(Publish{
		flags:    Flags{
			qos_minus_one: true
			topic_id_type: .short
		}
		topic_id: 0x6162
		data:     sn_literal_bytes('x')
	}), [u8(0x08), 0x0c, 0x62, 0x61, 0x62, 0x00, 0x00, 0x78])
}

fn test_decode_rejects_bad_input() {
	assert decode_fails([]u8{})
	// Declared length 5 but only 3 octets are present.
	assert decode_fails([u8(0x05), 0x00, 0x01])
	// 0x03 is a reserved message type.
	assert decode_fails([u8(0x02), 0x03])
	// ADVERTISE needs two more octets.
	assert decode_fails([u8(0x02), 0x00])
	// GWINFO with a trailing byte missing from the declared length.
	assert decode_fails([u8(0x04), 0x02, 0x01])
	// Reserved topic id type in PUBLISH flags.
	assert decode_fails([u8(0x07), 0x0c, 0x03, 0x00, 0x01, 0x00, 0x01])
}
