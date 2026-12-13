module sn

import net
import net.mqtt
import time

// max_datagram_size is the largest UDP payload, and so the largest MQTT-SN
// message a datagram can carry.
const max_datagram_size = 65535

// MessageHandler receives application messages from the gateway. The
// synchronous client calls it while it waits for a response, so it must not
// block for long.
pub type MessageHandler = fn (Publish)

// ClientOptions configures a Client.
@[params]
pub struct ClientOptions {
pub mut:
	// gateway is the gateway host name or address, optionally with a port.
	// When empty, discover_gateway broadcasts on the local network.
	gateway string
	// port is used when gateway does not include one.
	port int = 1883
	// timeout bounds control requests that wait for a gateway response.
	timeout time.Duration = 5 * time.second
	// search_timeout bounds gateway discovery.
	search_timeout time.Duration = 1 * time.second
}

// Client talks MQTT-SN to a gateway over UDP. It is synchronous: each control
// method sends a request and reads datagrams until the matching response
// arrives, dispatching any PUBLISH received in between to the message
// handler. A client is not safe for concurrent use.
pub struct Client {
pub mut:
	options ClientOptions
mut:
	socket      &net.UdpConn = unsafe { nil }
	gateway     net.Addr
	has_gateway bool
	next_msg_id u16
	handler     MessageHandler = unsafe { nil }
	incoming    map[u16]Publish
	connected   bool
	closed      bool
}

// new_client binds an ephemeral UDP socket and returns a Client. When
// options.gateway is set, requests go to it; otherwise call discover_gateway
// first.
pub fn new_client(options ClientOptions) !&Client {
	socket := net.listen_udp('0.0.0.0:0')!
	mut c := &Client{
		options: options
		socket:  socket
	}
	if options.gateway != '' {
		c.set_gateway(options.gateway, options.port)!
	}
	return c
}

// set_gateway resolves host to an address, appending port unless host already
// contains one.
fn (mut c Client) set_gateway(host string, port int) ! {
	address := if host.contains(':') { host } else { '${host}:${port}' }
	addrs := net.resolve_addrs_fuzzy(address, .udp)!
	if addrs.len == 0 {
		return err_no_gateway
	}
	c.gateway = addrs[0]
	c.has_gateway = true
}

// gateway_address returns the address requests are sent to.
pub fn (c &Client) gateway_address() string {
	if !c.has_gateway {
		return ''
	}
	return c.gateway.str()
}

// discover_gateway sends SEARCHGW and waits for a GWINFO, returning the
// gateway address. When no gateway is configured the search is broadcast.
pub fn (mut c Client) discover_gateway() !string {
	if c.closed {
		return err_closed
	}
	mut target := c.gateway
	if !c.has_gateway {
		target = net.resolve_addrs_fuzzy('255.255.255.255:${c.options.port}', .udp)![0]
	}
	c.send_to(target, SearchGw{
		radius: 1
	})!
	deadline := time.now().add(c.options.search_timeout)
	for {
		remaining := deadline - time.now()
		if remaining <= 0 {
			return err_timeout
		}
		c.socket.set_read_timeout(remaining)
		mut buf := []u8{len: max_datagram_size}
		n, from := c.socket.read(mut buf) or {
			if time.now() >= deadline {
				return err_timeout
			}
			return err
		}
		msg := decode(buf[..n]) or { continue }
		if msg is GwInfo {
			info := msg as GwInfo
			if info.gw_add.len == 4 {
				host := '${info.gw_add[0]}.${info.gw_add[1]}.${info.gw_add[2]}.${info.gw_add[3]}'
				c.set_gateway(host, c.options.port)!
			} else {
				c.gateway = from
				c.has_gateway = true
			}
			return c.gateway.str()
		}
	}
	return err_timeout
}

// next_id returns the next non-zero message id.
fn (mut c Client) next_id() u16 {
	c.next_msg_id++
	if c.next_msg_id == 0 {
		c.next_msg_id = 1
	}
	return c.next_msg_id
}

// send_to serialises msg and writes it to addr.
fn (mut c Client) send_to(addr net.Addr, msg Message) ! {
	data := msg.encode()!
	c.socket.write_to(addr, data)!
}

// send writes msg to the current gateway.
fn (mut c Client) send(msg Message) ! {
	if !c.has_gateway {
		return err_no_gateway
	}
	c.send_to(c.gateway, msg)!
}

// require_connected returns an error unless the session is established.
fn (c &Client) require_connected() ! {
	if c.closed {
		return err_closed
	}
	if !c.connected {
		return error('mqtt.sn: client is not connected')
	}
}

// deliver invokes the message handler, if one is set.
fn (mut c Client) deliver(p Publish) {
	handler := c.handler
	if handler != unsafe { nil } {
		handler(p)
	}
}

// handle_publish acknowledges an incoming PUBLISH as its QoS requires and
// delivers it to the handler.
fn (mut c Client) handle_publish(p Publish) ! {
	if p.flags.qos_minus_one {
		c.deliver(p)
		return
	}
	if p.flags.qos == .at_least_once {
		c.send(PubAck{
			topic_id:    p.topic_id
			msg_id:      p.msg_id
			return_code: .accepted
		})!
		c.deliver(p)
	} else if p.flags.qos == .exactly_once {
		c.incoming[p.msg_id] = p
		c.send(PubRec{
			msg_id: p.msg_id
		})!
	} else {
		c.deliver(p)
	}
}

// handle_pubrel completes an incoming QoS 2 exchange.
fn (mut c Client) handle_pubrel(p PubRel) ! {
	if p.msg_id in c.incoming {
		stored := c.incoming[p.msg_id]
		c.incoming.delete(p.msg_id)
		c.deliver(stored)
	}
	c.send(PubComp{
		msg_id: p.msg_id
	})!
}

// wait_for reads datagrams until a message of type expected arrives. Incoming
// PUBLISH and PUBREL messages are handled on the way.
fn (mut c Client) wait_for(expected MsgType) !Message {
	deadline := time.now().add(c.options.timeout)
	for {
		remaining := deadline - time.now()
		if remaining <= 0 {
			return err_timeout
		}
		c.socket.set_read_timeout(remaining)
		mut buf := []u8{len: max_datagram_size}
		n, _ := c.socket.read(mut buf) or {
			if time.now() >= deadline {
				return err_timeout
			}
			return err
		}
		msg := decode(buf[..n]) or { continue }
		match msg {
			Publish {
				c.handle_publish(msg)!
				continue
			}
			PubRel {
				c.handle_pubrel(msg)!
				continue
			}
			else {}
		}
		if msg.msg_type() == expected {
			return msg
		}
	}
	return err_timeout
}

// connect sends CONNECT and waits for an accepted CONNACK.
pub fn (mut c Client) connect(client_id string, clean_session bool, keep_alive time.Duration) ! {
	if c.closed {
		return err_closed
	}
	if !c.has_gateway {
		return err_no_gateway
	}
	if client_id.len == 0 || client_id.len > max_client_id_len {
		return error('mqtt.sn: client id must be 1 to ${max_client_id_len} bytes')
	}
	mut seconds := i64(keep_alive / time.second)
	if seconds < 0 {
		seconds = 0
	}
	if seconds > 65535 {
		seconds = 65535
	}
	c.send(Connect{
		flags:       Flags{
			clean_session: clean_session
		}
		protocol_id: 1
		duration:    u16(seconds)
		client_id:   client_id
	})!
	reply := c.wait_for(.connack)!
	ack := reply as ConnAck
	if ack.return_code != .accepted {
		return error('mqtt.sn: connection refused (${ack.return_code})')
	}
	c.connected = true
}

// is_connected reports whether the session handshake succeeded.
pub fn (c &Client) is_connected() bool {
	return c.connected && !c.closed
}

// register asks the gateway for a topic id and returns it.
pub fn (mut c Client) register(topic string) !u16 {
	c.require_connected()!
	msg_id := c.next_id()
	c.send(Register{
		msg_id:     msg_id
		topic_name: topic
	})!
	reply := c.wait_for(.regack)!
	ack := reply as RegAck
	if ack.msg_id != msg_id {
		return err_unexpected
	}
	if ack.return_code != .accepted {
		return error('mqtt.sn: register rejected (${ack.return_code})')
	}
	return ack.topic_id
}

// subscribe subscribes to topic at qos and returns the topic id the gateway
// granted.
pub fn (mut c Client) subscribe(topic string, qos mqtt.QoS) !u16 {
	c.require_connected()!
	msg_id := c.next_id()
	c.send(Subscribe{
		flags:      Flags{
			qos:           qos
			topic_id_type: .normal
		}
		msg_id:     msg_id
		topic_name: topic
	})!
	reply := c.wait_for(.suback)!
	ack := reply as SubAck
	if ack.msg_id != msg_id {
		return err_unexpected
	}
	if ack.return_code != .accepted {
		return error('mqtt.sn: subscription rejected (${ack.return_code})')
	}
	return ack.topic_id
}

// publish sends payload to topic_id and completes the QoS handshake: PUBACK
// for QoS 1, PUBREC/PUBREL/PUBCOMP for QoS 2.
pub fn (mut c Client) publish(topic_id u16, payload []u8, qos mqtt.QoS, retain bool) ! {
	c.require_connected()!
	mut msg_id := u16(0)
	if qos != .at_most_once {
		msg_id = c.next_id()
	}
	c.send(Publish{
		flags:    Flags{
			qos:           qos
			retain:        retain
			topic_id_type: .normal
		}
		topic_id: topic_id
		msg_id:   msg_id
		data:     payload
	})!
	match qos {
		.at_most_once {}
		.at_least_once {
			reply := c.wait_for(.puback)!
			ack := reply as PubAck
			if ack.msg_id != msg_id {
				return err_unexpected
			}
			if ack.return_code != .accepted {
				return error('mqtt.sn: publish rejected (${ack.return_code})')
			}
		}
		.exactly_once {
			rec := c.wait_for(.pubrec)! as PubRec
			if rec.msg_id != msg_id {
				return err_unexpected
			}
			c.send(PubRel{
				msg_id: msg_id
			})!
			comp := c.wait_for(.pubcomp)! as PubComp
			if comp.msg_id != msg_id {
				return err_unexpected
			}
		}
	}
}

// unsubscribe_topic cancels a normal subscription using its original topic filter.
pub fn (mut c Client) unsubscribe_topic(topic string) ! {
	c.require_connected()!
	msg_id := c.next_id()
	c.send(Unsubscribe{
		flags:      Flags{ topic_id_type: .normal }
		msg_id:     msg_id
		topic_name: topic
	})!
	c.wait_unsuback(msg_id)!
}

// unsubscribe cancels a subscription to a predefined topic ID.
pub fn (mut c Client) unsubscribe(topic_id u16) ! {
	c.require_connected()!
	msg_id := c.next_id()
	c.send(Unsubscribe{
		flags:    Flags{
			topic_id_type: .predefined
		}
		msg_id:   msg_id
		topic_id: topic_id
	})!
	c.wait_unsuback(msg_id)!
}

fn (mut c Client) wait_unsuback(msg_id u16) ! {
	reply := c.wait_for(.unsuback)!
	ack := reply as UnsubAck
	if ack.msg_id != msg_id {
		return err_unexpected
	}
}

// ping checks that the gateway is alive.
pub fn (mut c Client) ping() ! {
	if c.closed {
		return err_closed
	}
	c.send(PingReq{})!
	c.wait_for(.pingresp)!
}

// disconnect ends the session. The socket stays open until close.
pub fn (mut c Client) disconnect() ! {
	if c.closed {
		return err_closed
	}
	if c.connected {
		c.send(Disconnect{})!
		c.connected = false
	}
}

// set_message_handler installs the callback for gateway PUBLISH messages.
pub fn (mut c Client) set_message_handler(handler fn (Publish)) {
	c.handler = handler
}

// close closes the UDP socket.
pub fn (mut c Client) close() ! {
	if c.closed {
		return
	}
	c.closed = true
	c.connected = false
	c.socket.close()!
}
