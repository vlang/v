module mdns

import net
import sync

// Service is one DNS-SD service instance to advertise, such as
// `Living room sensor._http._tcp.local`.
pub struct Service {
pub mut:
	// instance is the human-readable name, including literal dots and backslashes.
	instance string
	// kind is the service type, for example `_http._tcp`.
	kind string
	// host is the host name without the `.local` suffix.
	host string
	port u16
	// addresses are the host's IPv4 addresses, as dotted quads.
	addresses []string
	txt       map[string]string
}

// ResponderOptions configures the responder.
@[params]
pub struct ResponderOptions {
pub mut:
	// port is the mDNS port; 0 picks an ephemeral one, mostly for tests.
	port int = default_port
	// interface_addr selects the multicast interface, empty for the default.
	interface_addr string
}

// Responder advertises services over mDNS.
pub struct Responder {
pub mut:
	services []Service
mut:
	socket  &net.UdpConn = unsafe { nil }
	mu      &sync.Mutex  = unsafe { nil }
	stopped bool
	port    int
}

// new_responder binds the mDNS socket and joins the multicast group.
pub fn new_responder(options ResponderOptions) !&Responder {
	mut socket := net.listen_udp('0.0.0.0:${options.port}')!
	mut ready := false
	defer {
		if !ready {
			socket.close() or {}
		}
	}
	socket.join_multicast_group(multicast_group_v4, options.interface_addr)!
	if options.interface_addr != '' {
		socket.set_multicast_interface(options.interface_addr)!
	}
	port := socket.sock.address()!.port()!
	ready = true
	return &Responder{
		socket: socket
		mu:     &sync.Mutex{}
		port:   int(port)
	}
}

// port returns the bound mDNS port.
pub fn (r &Responder) port() int {
	return r.port
}

// add_service registers a service to advertise.
pub fn (mut r Responder) add_service(service Service) {
	r.mu.lock()
	r.services << service
	r.mu.unlock()
}

fn (mut r Responder) service_snapshot() []Service {
	r.mu.lock()
	defer { r.mu.unlock() }
	return r.services.clone()
}

// records returns all records of the service, in DNS-SD order.
fn (s Service) records() ![]Record {
	instance_fqdn := '${escape_label(s.instance)}.${s.kind}.local.'
	kind_fqdn := '${s.kind}.local.'
	host_fqdn := '${s.host}.local.'
	mut records := []Record{}
	records << ptr_record(kind_fqdn, instance_fqdn, ttl_other)!
	records << srv_record(instance_fqdn, host_fqdn, s.port, ttl_host)!
	records << txt_record(instance_fqdn, s.txt, ttl_other)
	for address in s.addresses {
		records << a_record(host_fqdn, address, ttl_host)!
	}
	return records
}

// multicast_addr returns the IPv4 mDNS group address for the bound port.
fn (r &Responder) multicast_addr() net.Addr {
	return net.new_ip(u16(r.port), multicast_addr_v4())
}

// send_multicast writes a message to the mDNS group.
fn (mut r Responder) send_multicast(data []u8) ! {
	r.socket.write_to(r.multicast_addr(), data)!
}

// announce sends all records of all services, as a device does when it joins
// the network. When ttl_override is set (0 for a goodbye), it replaces each
// record's TTL.
pub fn (mut r Responder) announce(ttl_override ?u32) ! {
	mut answers := []Record{}
	mut additionals := []Record{}
	for s in r.service_snapshot() {
		for record in s.records()! {
			mut rec := record
			if ttl := ttl_override {
				rec.ttl = ttl
			}
			if rec.rtype == rtype_ptr {
				answers << rec
			} else {
				additionals << rec
			}
		}
	}
	if answers.len == 0 {
		return
	}
	msg := Message{
		flags:       flag_response | flag_authoritative
		answers:     answers
		additionals: additionals
	}
	r.send_multicast(msg.encode()!)!
}

// goodbye withdraws every service by announcing it with TTL 0.
pub fn (mut r Responder) goodbye() ! {
	r.announce(?u32(0))!
}

// run answers queries until stop is called.
pub fn (mut r Responder) run() ! {
	mut buf := []u8{len: 1500}
	for {
		if r.is_stopped() {
			return
		}
		n, sender := r.socket.read(mut buf) or {
			if r.is_stopped() {
				return
			}
			if err.code() == net.err_timed_out_code {
				continue
			}
			return err
		}
		if n == 0 {
			continue
		}
		query := decode(buf[..n]) or { continue }
		// Only queries are answered; other devices' responses are ignored.
		if query.flags & flag_response != 0 {
			continue
		}
		r.answer_query(query, sender)!
	}
}

fn (r &Responder) is_stopped() bool {
	r.mu.lock()
	defer { r.mu.unlock() }
	return r.stopped
}

// stop ends run and closes the socket. It is safe to call from another thread.
pub fn (mut r Responder) stop() {
	r.mu.lock()
	r.stopped = true
	r.mu.unlock()
	r.socket.close() or {}
}

// answer_query replies to the questions in query that name our services.
fn (mut r Responder) answer_query(query Message, sender net.Addr) ! {
	mut answers := []Record{}
	mut additionals := []Record{}
	mut seen := map[string]bool{}
	legacy := int(sender.port()!) != r.port
	mut unicast := legacy
	services := r.service_snapshot()
	for q in query.questions {
		if q.unicast_response {
			unicast = true
		}
		for s in services {
			records := s.records()!
			mut matched := false
			for record in records {
				if record.name.to_lower() != q.name.to_lower() {
					continue
				}
				if q.qtype != rtype_any && q.qtype != record.rtype {
					continue
				}
				matched = true
				key := '${record.rtype}:${record.name}:${record.data.bytestr()}'
				if key !in seen {
					seen[key] = true
					answers << record
				}
			}
			if matched {
				// A DNS-SD answer is far more useful with the SRV, TXT and
				// address records that describe the instance.
				for record in records {
					if record.rtype == rtype_ptr {
						continue
					}
					key := '${record.rtype}:${record.name}:${record.data.bytestr()}'
					if key !in seen {
						seen[key] = true
						additionals << record
					}
				}
			}
		}
	}
	if answers.len == 0 {
		return
	}
	if legacy {
		// Legacy DNS replies echo the questions and omit the cache-flush bit.
		for mut record in answers {
			record.cls &= ~cache_flush_bit
			if record.ttl > 10 { record.ttl = 10 }
		}
		for mut record in additionals {
			record.cls &= ~cache_flush_bit
			if record.ttl > 10 { record.ttl = 10 }
		}
	}
	msg := Message{
		id:          if legacy { query.id } else { u16(0) }
		questions:   if legacy { query.questions } else { []Question{} }
		flags:       flag_response | flag_authoritative
		answers:     answers
		additionals: additionals
	}
	encoded := msg.encode()!
	if unicast {
		r.socket.write_to(sender, encoded)!
	} else {
		r.send_multicast(encoded)!
	}
}
