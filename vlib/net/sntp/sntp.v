// SNTP (RFC 4330) client.
//
// Simple Network Time Protocol lets a device without an RTC learn the
// wall-clock time from a server, which TLS certificate validation and
// timestamped telemetry both need. The module can also be used to serve time
// in tests or on a gateway, since the packet codec is public.
module sntp

import net
import time

// ntp_epoch_offset is the number of seconds between 1900-01-01, the NTP epoch,
// and 1970-01-01, the Unix epoch.
pub const ntp_epoch_offset = i64(2_208_988_800)

// default_server is the public pool used when no server is configured.
pub const default_server = 'pool.ntp.org'

// default_port is the well-known SNTP port.
pub const default_port = 123

// default_timeout bounds a query when none is configured.
pub const default_timeout = 5 * time.second

// Mode is the NTP mode field.
pub enum Mode {
	symmetric_active  = 1
	symmetric_passive = 2
	client            = 3
	server            = 4
	broadcast         = 5
}

// Packet is the 48-byte NTP packet used by SNTP. Only the fields SNTP needs
// are interpreted; the rest round-trip unchanged.
pub struct Packet {
pub mut:
	leap_indicator      u8
	version             u8   = 4
	mode                Mode = .client
	stratum             u8
	poll                i8
	precision           i8
	root_delay          u32
	root_dispersion     u32
	reference_id        u32
	reference_timestamp u64
	origin_timestamp    u64
	receive_timestamp   u64
	transmit_timestamp  u64
}

// encode serialises p into the 48-byte wire form.
pub fn (p Packet) encode() []u8 {
	mut out := []u8{len: 48}
	out[0] = (p.leap_indicator & 0x03) << 6 | (p.version & 0x07) << 3 | (u8(p.mode) & 0x07)
	out[1] = p.stratum
	out[2] = u8(p.poll)
	out[3] = u8(p.precision)
	write_u32(mut out, 4, p.root_delay)
	write_u32(mut out, 8, p.root_dispersion)
	write_u32(mut out, 12, p.reference_id)
	write_u64(mut out, 16, p.reference_timestamp)
	write_u64(mut out, 24, p.origin_timestamp)
	write_u64(mut out, 32, p.receive_timestamp)
	write_u64(mut out, 40, p.transmit_timestamp)
	return out
}

// decode parses a 48-byte NTP packet. Short or unsupported packets are errors.
pub fn decode(data []u8) !Packet {
	if data.len < 48 {
		return error('sntp: packet is ${data.len} bytes, need 48')
	}
	version := (data[0] >> 3) & 0x07
	if version < 3 || version > 4 {
		return error('sntp: unsupported version ${version}')
	}
	mode_int := data[0] & 0x07
	mode := match mode_int {
		1 { Mode.symmetric_active }
		2 { Mode.symmetric_passive }
		3 { Mode.client }
		4 { Mode.server }
		5 { Mode.broadcast }
		else { return error('sntp: unsupported mode ${mode_int}') }
	}
	return Packet{
		leap_indicator:      (data[0] >> 6) & 0x03
		version:             version
		mode:                mode
		stratum:             data[1]
		poll:                i8(data[2])
		precision:           i8(data[3])
		root_delay:          read_u32(data, 4)
		root_dispersion:     read_u32(data, 8)
		reference_id:        read_u32(data, 12)
		reference_timestamp: read_u64(data, 16)
		origin_timestamp:    read_u64(data, 24)
		receive_timestamp:   read_u64(data, 32)
		transmit_timestamp:  read_u64(data, 40)
	}
}

fn write_u32(mut out []u8, at int, n u32) {
	out[at] = u8(n >> 24)
	out[at + 1] = u8(n >> 16)
	out[at + 2] = u8(n >> 8)
	out[at + 3] = u8(n)
}

fn write_u64(mut out []u8, at int, n u64) {
	write_u32(mut out, at, u32(n >> 32))
	write_u32(mut out, at + 4, u32(n))
}

fn read_u32(data []u8, at int) u32
	requires
		at >= 0
		at <= data.len - 4
{
	return u32(data[at]) << 24 | u32(data[at + 1]) << 16 | u32(data[at + 2]) << 8 | u32(data[at + 3])
}

fn read_u64(data []u8, at int) u64
	requires
		at >= 0
		at <= data.len - 8
{
	return u64(read_u32(data, at)) << 32 | u64(read_u32(data, at + 4))
}

// ntp_to_unix_micros converts a 64-bit NTP timestamp to Unix microseconds. The
// NTP seconds field wraps in 2036, so the era closest to reference_micros is
// chosen.
pub fn ntp_to_unix_micros(ntp u64, reference_micros i64) i64 {
	seconds := i64(u32(ntp >> 32))
	fraction := i64(ntp & 0xffff_ffff)
	mut unix_seconds := seconds - ntp_epoch_offset
	reference_seconds := reference_micros / 1_000_000
	for unix_seconds - reference_seconds > 0x7fff_ffff {
		unix_seconds -= 0x1_0000_0000
	}
	for reference_seconds - unix_seconds > 0x7fff_ffff {
		unix_seconds += 0x1_0000_0000
	}
	microseconds := (fraction * 1_000_000) >> 32
	return unix_seconds * 1_000_000 + microseconds
}

// unix_micros_to_ntp converts Unix microseconds to a 64-bit NTP timestamp.
pub fn unix_micros_to_ntp(micros i64) u64 {
	mut seconds := micros / 1_000_000 + ntp_epoch_offset
	mut us := micros % 1_000_000
	// NTP stores a nonnegative fraction of the preceding whole second.
	if us < 0 {
		seconds--
		us += 1_000_000
	}
	fraction := (us << 32) / 1_000_000
	return u64(u32(seconds & i64(0xffff_ffff))) << 32 | u64(u32(fraction & i64(0xffff_ffff)))
}

// QueryOptions configures a query.
@[params]
pub struct QueryOptions {
pub mut:
	server  string        = default_server
	port    int           = default_port
	timeout time.Duration = default_timeout
}

// Result is a completed time exchange.
pub struct Result {
pub:
	// offset is the server clock minus the local clock.
	offset time.Duration
	// delay is the round-trip delay.
	delay time.Duration
	// server_time is the local clock corrected by offset.
	server_time time.Time
	stratum     u8
	// reference_id names the server's clock source, or a kiss code.
	reference_id u32
}

fn (opts QueryOptions) endpoint() string {
	host := if opts.server.contains(':') && !opts.server.starts_with('[') {
		'[${opts.server}]'
	} else {
		opts.server
	}
	return '${host}:${opts.port}'
}

// query accepts hostnames and IPv4 or IPv6 addresses, including bracketed IPv6.
// It exchanges one packet with an SNTP server and computes the clock
// offset and round-trip delay. Only replies from the queried endpoint that echo the timestamp
// and provide usable receive and transmit timestamps can supply a time sample.
pub fn query(opts QueryOptions) !Result {
	if opts.port <= 0 || opts.port > 65535 {
		return error('sntp: invalid port ${opts.port}')
	}
	mut conn := net.dial_udp(opts.endpoint())!
	defer {
		conn.close() or {}
	}
	remote := conn.sock.remote() or { return error('sntp: no remote address') }
	expected := remote.str()
	conn.set_write_timeout(opts.timeout)
	t1 := time.now().unix_micro()
	request := Packet{
		version:            4
		mode:               .client
		transmit_timestamp: unix_micros_to_ntp(t1)
	}
	conn.write(request.encode())!
	mut buf := []u8{len: 68}
	conn.set_read_deadline(time.now().add(opts.timeout))
	mut n := 0
	for {
		size, from := conn.read(mut buf)!
		if from.str() == expected {
			n = size
			break
		}
	}
	t4 := time.now().unix_micro()
	if n < 48 {
		return error('sntp: short response (${n} bytes)')
	}
	response := decode(buf[..n])!
	if response.mode != .server {
		return error('sntp: response has mode ${response.mode}')
	}
	if response.origin_timestamp != request.transmit_timestamp {
		return error('sntp: reply origin timestamp does not match the request')
	}
	if response.leap_indicator == 3 || response.stratum >= 16 {
		return error('sntp: server clock is not synchronised')
	}
	if response.stratum == 0 {
		return error("sntp: kiss-o'-death ${kiss_code(response.reference_id)}")
	}
	if response.receive_timestamp == 0 {
		return error('sntp: server sent no receive timestamp')
	}
	if response.transmit_timestamp == 0 {
		return error('sntp: server sent no transmit timestamp')
	}
	t2 := ntp_to_unix_micros(response.receive_timestamp, t4)
	t3 := ntp_to_unix_micros(response.transmit_timestamp, t4)
	offset := ((t2 - t1) + (t3 - t4)) / 2
	delay := (t4 - t1) - (t3 - t2)
	return Result{
		offset:       time.Duration(offset * 1000)
		delay:        time.Duration(delay * 1000)
		server_time:  time.unix_micro(t4 + offset)
		stratum:      response.stratum
		reference_id: response.reference_id
	}
}

// kiss_code renders a four-byte reference identifier.
fn kiss_code(id u32) string {
	mut bytes := []u8{len: 4}
	bytes[0] = u8(id >> 24)
	bytes[1] = u8(id >> 16)
	bytes[2] = u8(id >> 8)
	bytes[3] = u8(id)
	return bytes.bytestr()
}
