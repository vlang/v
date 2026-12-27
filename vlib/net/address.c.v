module net

import io.util
import net.conv
import os

union AddrData {
	Unix
	Ip
	Ip6
}

const addr_ip6_any = [16]u8{init: u8(0)}
const addr_ip_any = [4]u8{init: u8(0)}

fn set_addr_family(mut a Addr, family AddrFamily, sockaddr_size u32) {
	unsafe {
		// Addr starts with `len, f` on BSD/Darwin, but with `f` elsewhere.
		$if macos || freebsd || openbsd || netbsd || dragonfly {
			mut raw := &u8(&a)
			raw[0] = u8(sockaddr_size)
			raw[1] = u8(family)
		} $else {
			*(&u16(&a)) = u16(family)
		}
	}
}

// new_ip6 creates a new Addr from the IP6 address family, based on the given port and addr
pub fn new_ip6(port u16, addr [16]u8) Addr {
	n_port := conv.hton16(port)
	mut a := Addr{
		addr: AddrData{
			Ip6: Ip6{
				port: n_port
			}
		}
	}
	set_addr_family(mut a, .ip6, sizeof(C.sockaddr_in6))
	unsafe { vmemcpy(&a.addr.Ip6.addr[0], &addr[0], 16) }
	return a
}

// new_ip creates a new Addr from the IPv4 address family, based on the given port and addr
pub fn new_ip(port u16, addr [4]u8) Addr {
	n_port := conv.hton16(port)
	mut a := Addr{
		addr: AddrData{
			Ip: Ip{
				port: n_port
			}
		}
	}
	set_addr_family(mut a, .ip, sizeof(C.sockaddr_in))
	unsafe { vmemcpy(&a.addr.Ip.addr[0], &addr[0], 4) }
	return a
}

fn temp_unix() !Addr {
	// create a temp file to get a filename
	// close it
	// remove it
	// then reuse the filename
	mut file, filename := util.temp_file()!
	file.close()
	os.rm(filename)!
	addrs := resolve_addrs(filename, .unix, .udp)!
	return addrs[0]
}

// family returns the family/kind of the given address `a`
pub fn (a Addr) family() AddrFamily {
	return unsafe { AddrFamily(a.f) }
}

// port returns the ip or ip6 port of the given address `a`
pub fn (a Addr) port() !u16 {
	match unsafe { AddrFamily(a.f) } {
		.ip {
			unsafe {
				return conv.ntoh16(a.addr.Ip.port)
			}
		}
		.ip6 {
			unsafe {
				return conv.ntoh16(a.addr.Ip6.port)
			}
		}
		.unix {
			return error('unix addr has no port')
		}
		.unspec {
			return error('cannot find port for unspec addr family')
		}
	}
}

const max_ip_len = 24
const max_ip6_len = 46

// str returns a string representation of `a`
pub fn (a Ip) str() string {
	buf := [max_ip_len]char{}

	res := &char(C.inet_ntop(i32(AddrFamily.ip), &a.addr, &buf[0], buf.len))

	if res == 0 {
		return '<Unknown>'
	}

	saddr := unsafe { cstring_to_vstring(res) }
	port := conv.ntoh16(a.port)
	return '${saddr}:${port}'
}

// str returns a string representation of `a`. The IPv6 portion is
// rendered per RFC 5952 by canonical_ipv6_from_bytes (pure V), instead
// of libc's inet_ntop, which historically emits the deprecated
// IPv4-compatible mixed form (`::a.b.c.d`) for any address with the
// upper 96 bits zero.
//
// A non-zero `scope_id` is appended as an RFC 4007 zone identifier, as in
// `[fe80::1%3]:8080`. Without it, link-local peers reached over different
// interfaces are indistinguishable, and the address cannot be dialled back:
// a link-local address only identifies a host together with its zone. The
// zone is the numeric interface index the kernel reported, which is what
// `getaddrinfo` (and so `net.dial_tcp`/`split_address`) accepts here, since
// V does not wrap `if_indextoname` to map it to a name.
//
// scope_id is zero for every global and loopback address, so ordinary IPv6
// addresses render exactly as before.
pub fn (a Ip6) str() string {
	saddr := canonical_ipv6_from_bytes(a.addr[..]) or { return '<Unknown>' }
	port := conv.ntoh16(a.port)
	if a.scope_id != 0 {
		return '[${saddr}%${a.scope_id}]:${port}'
	}
	return '[${saddr}]:${port}'
}

const aoffset = __offsetof(Addr, addr)

// len returns the length in bytes of the address `a`, depending on its family
pub fn (a &Addr) len() u32 {
	match a.family() {
		.ip {
			return sizeof(Ip) + aoffset
		}
		.ip6 {
			return sizeof(Ip6) + aoffset
		}
		.unix {
			return sizeof(Unix) + aoffset
		}
		else {
			panic('Unknown address family')
		}
	}
}

// resolve_addrs converts the given `addr`, `family` and `typ` to a list of addresses.
// Numeric addresses and Unix paths resolve locally; host names may block in the
// system DNS resolver with no V-level timeout.
pub fn resolve_addrs(addr string, family AddrFamily, typ SocketType) ![]Addr {
	match family {
		.ip, .ip6, .unspec {
			return resolve_ipaddrs(addr, family, typ)
		}
		.unix {
			resolved := Unix{}

			if addr.len > max_unix_path {
				return error('net: resolve_addrs Unix socket address is too long')
			}

			// Copy the unix path into the address struct
			unsafe {
				C.memcpy(&resolved.path, addr.str, addr.len)
			}

			return [
				Addr{
					f:    u8(AddrFamily.unix)
					addr: AddrData{
						Unix: resolved
					}
				},
			]
		}
	}
}

// resolve_addrs_fuzzy converts the given `addr` and `typ` to a list of addresses.
// Like resolve_addrs, it may block in DNS resolution for host names.
pub fn resolve_addrs_fuzzy(addr string, typ SocketType) ![]Addr {
	if addr.len == 0 {
		return error('none')
	}

	// Use a small heuristic to figure out what address family this is
	// (out of the ones that we support)

	if addr.contains(':') {
		// Colon is a reserved character in unix paths
		// so this must be an ip address
		return resolve_addrs(addr, .unspec, typ)
	}

	return resolve_addrs(addr, .unix, typ)
}

fn wrap_getaddrinfo_error(code int) ! {
	if code == 0 {
		return
	}
	$if windows {
		socket_error(0 - code)!
	} $else {
		if code == C.EAI_SYSTEM {
			err_code := error_code()
			return error_with_code('net: getaddrinfo failed: ${os.posix_get_error_msg(err_code)}',
				err_code)
		}
		return error_with_code('net: getaddrinfo failed: ${unsafe { cstring_to_vstring(C.gai_strerror(code)) }}',
			code)
	}
}

// resolve_ipaddrs converts the given `addr`, `family` and `typ` to a list of addresses.
// An empty address returns an error; `:port` selects the wildcard address.
// Numeric literals and `:port` resolve locally; host names may block in the
// system DNS resolver (`getaddrinfo`) with no V-level timeout.
@[manualfree]
pub fn resolve_ipaddrs(addr string, family AddrFamily, typ SocketType) ![]Addr {
	if addr.len == 0 {
		return error('net: expected a host, got an empty string')
	}

	address, port := split_address(addr)!
	defer {
		unsafe { address.free() }
	}

	if addr[0] == `:` {
		match family {
			.ip6 {
				mut addresses := [Addr{}]
				set_addr_family(mut addresses[0], .ip6, sizeof(C.sockaddr_in6))
				unsafe { addresses[0].addr.Ip6.port = conv.hton16(port) }
				return addresses
			}
			.ip, .unspec {
				mut addresses := [Addr{}]
				set_addr_family(mut addresses[0], .ip, sizeof(C.sockaddr_in))
				unsafe { addresses[0].addr.Ip.port = conv.hton16(port) }
				return addresses
			}
			else {}
		}
	}

	mut hints := C.addrinfo{
		// ai_family: int(family)
		// ai_socktype: int(typ)
		// ai_flags: C.AI_PASSIVE
	}
	unsafe { vmemset(&hints, 0, int(sizeof(hints))) }
	hints.ai_family = int(family)
	hints.ai_socktype = int(typ)
	hints.ai_flags = C.AI_PASSIVE

	results := &C.addrinfo(nil)

	sport := '${port}'
	defer {
		unsafe { sport.free() }
	}

	wrap_getaddrinfo_error(C.getaddrinfo(&char(address.str), &char(sport.str), &hints, &results))!

	defer {
		C.freeaddrinfo(results)
	}

	// Now that we have our linked list of addresses
	// convert them into an array
	mut addresses := []Addr{}

	for result := unsafe { results }; !isnil(result); result = result.ai_next {
		match unsafe { AddrFamily(result.ai_family) } {
			.ip, .ip6 {
				addresses << Addr{}
				// Fill the array's owned storage directly. Taking the address of a
				// temporary Addr can heap-promote a separate copy for every result.
				unsafe {
					C.memcpy(&addresses[addresses.len - 1], result.ai_addr, result.ai_addrlen)
				}
			}
			else {
				panic('Unexpected address family ' + result.ai_family.str())
			}
		}
	}

	return addresses
}

// str returns a string representation of the address `a`
pub fn (a Addr) str() string {
	match unsafe { AddrFamily(a.f) } {
		.ip {
			unsafe {
				return a.addr.Ip.str()
			}
		}
		.ip6 {
			unsafe {
				return a.addr.Ip6.str()
			}
		}
		.unix {
			unsafe {
				return tos_clone(a.addr.Unix.path[0..max_unix_path].data)
			}
		}
		.unspec {
			return '<.unspec>'
		}
	}
}

// addr_from_socket_handle returns an address, based on the given integer socket `handle`
pub fn addr_from_socket_handle(handle int) !Addr {
	mut addr := Addr{
		addr: AddrData{
			Ip6: Ip6{}
		}
	}
	mut size := u32(sizeof(addr))
	socket_error_message(C.getsockname(handle, voidptr(&addr), &size),
		'addr_from_socket_handle failed')!
	return addr
}

// peer_addr_from_socket_handle retrieves the ip address and port number, given a socket handle
pub fn peer_addr_from_socket_handle(handle int) !Addr {
	mut addr := Addr{
		addr: AddrData{
			Ip6: Ip6{}
		}
	}
	mut size := u32(sizeof(Addr))
	socket_error_message(C.getpeername(handle, voidptr(&addr), &size),
		'peer_addr_from_socket_handle failed')!
	return addr
}
