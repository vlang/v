module mdns

import net
import time

// BrowseOptions configures a discovery run.
@[params]
pub struct BrowseOptions {
pub mut:
	// port is the destination port. Zero selects the standard mDNS port.
	port int = default_port
	// timeout is how long to listen for answers.
	timeout time.Duration = 2 * time.second
	// interface_addr selects the multicast interface, empty for the default.
	interface_addr string
}

// DiscoveredService is one service instance found by browse.
pub struct DiscoveredService {
pub:
	instance  string
	kind      string
	host      string
	port      u16
	addresses []string
	txt       map[string]string
}

// browse queries for a service type such as `_http._tcp` and collects the
// answers received during the timeout. Responders usually include the SRV,
// TXT and address records alongside the PTR answer, which is what this
// browser assembles.
pub fn browse(kind string, options BrowseOptions) ![]DiscoveredService {
	// A one-shot query uses an ephemeral source port (RFC 6762 section 5.1).
	// This also lets the browser coexist with a local responder.
	mut socket := net.listen_udp('0.0.0.0:0')!
	defer {
		socket.close() or {}
	}
	if options.interface_addr != '' {
		socket.set_multicast_interface(options.interface_addr)!
	}
	kind_fqdn := if kind.ends_with('.') { kind } else { '${kind}.local.' }
	query := Message{
		id:        socket.sock.address()!.port()!
		questions: [Question{
			name:  kind_fqdn
			qtype: rtype_ptr
		}]
	}
	destination := if options.port == 0 { default_port } else { options.port }
	group := net.new_ip(u16(destination), multicast_addr_v4())
	socket.write_to(group, query.encode()!)!
	mut instances := map[string]string{}
	mut srvs := map[string]Record{}
	mut txts := map[string]map[string]string{}
	mut addresses := map[string][]string{}
	deadline := time.now().add(options.timeout)
	mut buf := []u8{len: 1500}
	for {
		if deadline - time.now() <= 0 {
			break
		}
		socket.set_read_deadline(deadline)
		n, _ := socket.read(mut buf) or {
			if err.code() == net.err_timed_out_code { break }
			return err
		}
		msg := decode(buf[..n]) or { continue }
		if msg.flags & flag_response == 0 || msg.id != query.id {
			continue
		}
		for records in [msg.answers, msg.additionals] {
			for record in records {
				if record.ttl == 0 {
					continue
				}
				name := record.name.to_lower()
				if record.rtype == rtype_ptr {
					target := record.ptr_target() or { continue }
					if name == kind_fqdn.to_lower() {
						instances[target.to_lower()] = target
					}
				} else if record.rtype == rtype_srv {
					srvs[name] = record
				} else if record.rtype == rtype_txt {
					txts[name] = record.txt_entries() or { map[string]string{} }
				} else if record.rtype == rtype_a {
					if address := record.a_address() {
						if address !in addresses[name] {
							addresses[name] << address
						}
					}
				} else if record.rtype == rtype_aaaa {
					if address := record.aaaa_address() {
						if address !in addresses[name] {
							addresses[name] << address
						}
					}
				}
			}
		}
	}
	mut found := []DiscoveredService{}
	for instance_fqdn, display_name in instances {
		srv := srvs[instance_fqdn] or { continue }
		host := srv.srv_target() or { '' }
		suffix := '.${kind_fqdn.to_lower()}'
		instance := if instance_fqdn.ends_with(suffix) {
			unescape_label(display_name[..display_name.len - suffix.len])
		} else {
			display_name.trim_right('.')
		}
		found << DiscoveredService{
			instance:  instance
			kind:      kind
			host:      host
			port:      srv.srv_port() or { 0 }
			addresses: addresses[host.to_lower()] or { [] }
			txt:       txts[instance_fqdn] or { map[string]string{} }
		}
	}
	found.sort(a.instance < b.instance)
	return found
}
