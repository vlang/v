module modbus

import net
import sync

// Device is the datastore behind a Modbus server. Implement it to expose
// sensors, relays or a gateway's state over Modbus.
pub interface Device {
mut:
	read_coils(start u16, count int) ![]bool
	read_discrete_inputs(start u16, count int) ![]bool
	read_holding_registers(start u16, count int) ![]u16
	read_input_registers(start u16, count int) ![]u16
	write_coils(start u16, values []bool) !
	write_registers(start u16, values []u16) !
}

// TcpServer is a Modbus TCP server.
pub struct TcpServer {
pub:
	address string
mut:
	listener &net.TcpListener = unsafe { nil }
	device   Device
	mu       &sync.Mutex = unsafe { nil }
	stopped  bool
}

// new_tcp_server binds address (`host:port`, port 0 for an ephemeral one) and
// serves device over Modbus TCP.
pub fn new_tcp_server(address string, device Device) !&TcpServer {
	listener := net.listen_tcp(.ip, address)!
	return &TcpServer{
		address:  address
		listener: listener
		device:   device
		mu:       &sync.Mutex{}
	}
}

// local_addr returns the bound address, useful when the port was 0.
pub fn (s &TcpServer) local_addr() !net.Addr {
	return s.listener.addr()!
}

// serve accepts connections until stop is called. Connections are handled one
// at a time.
pub fn (mut s TcpServer) serve() ! {
	for {
		s.mu.lock()
		stopped := s.stopped
		s.mu.unlock()
		if stopped {
			return
		}
		mut conn := s.listener.accept() or {
			s.mu.lock()
			stopped_now := s.stopped
			s.mu.unlock()
			if stopped_now {
				return
			}
			return err
		}
		s.handle_connection(mut conn) or {}
		conn.close() or {}
	}
}

// stop ends serve and closes the listener.
pub fn (mut s TcpServer) stop() {
	s.mu.lock()
	s.stopped = true
	s.mu.unlock()
	s.listener.close() or {}
}

fn (mut s TcpServer) handle_connection(mut conn net.Connection) ! {
	for {
		header := read_exact(mut conn, 7)!
		mbap := parse_mbap(header)!
		if mbap.protocol != 0 {
			return err_bad_protocol
		}
		if mbap.length < 1 {
			return err_short_frame
		}
		pdu := read_exact(mut conn, int(mbap.length) - 1)!
		if pdu.len == 0 {
			return err_short_frame
		}
		response := s.dispatch(pdu)
		conn.write(build_mbap(mbap.transaction, mbap.unit, response))!
	}
}

// exception_pdu builds an exception response for function.
fn exception_pdu(function u8, code u8) []u8 {
	mut pdu := []u8{cap: 2}
	pdu << (function | 0x80)
	pdu << code
	return pdu
}

// bits_pdu builds a read-bits response.
fn bits_pdu(function u8, bits []bool) []u8 {
	packed := pack_bits(bits)
	mut pdu := []u8{cap: 2 + packed.len}
	pdu << function
	pdu << u8(packed.len)
	pdu << packed
	return pdu
}

// registers_pdu builds a read-registers response.
fn registers_pdu(function u8, values []u16) []u8 {
	data := registers_to_bytes(values)
	mut pdu := []u8{cap: 2 + data.len}
	pdu << function
	pdu << u8(data.len)
	pdu << data
	return pdu
}

// address_and_count reads the two u16 arguments shared by read requests.
fn address_and_count(rest []u8) !(u16, int) {
	if rest.len != 4 {
		return err_short_frame
	}
	return u16(rest[0]) << 8 | u16(rest[1]), int(u16(rest[2]) << 8 | u16(rest[3]))
}

// dispatch executes one request PDU and returns the response PDU. Device
// failures become exception 4, malformed requests exception 3 and unknown
// functions exception 1.
fn (mut s TcpServer) dispatch(pdu []u8) []u8 {
	function := pdu[0]
	rest := if pdu.len > 1 { pdu[1..] } else { []u8{} }
	match function {
		fc_read_coils {
			address, count := address_and_count(rest) or {
				return exception_pdu(function, 3)
			}
			if count < 1 || count > max_read_bits {
				return exception_pdu(function, 3)
			}
			bits := s.device.read_coils(address, count) or {
				return exception_pdu(function, 4)
			}
			if bits.len != count {
				return exception_pdu(function, 4)
			}
			return bits_pdu(function, bits)
		}
		fc_read_discrete_inputs {
			address, count := address_and_count(rest) or {
				return exception_pdu(function, 3)
			}
			if count < 1 || count > max_read_bits {
				return exception_pdu(function, 3)
			}
			bits := s.device.read_discrete_inputs(address, count) or {
				return exception_pdu(function, 4)
			}
			if bits.len != count {
				return exception_pdu(function, 4)
			}
			return bits_pdu(function, bits)
		}
		fc_read_holding_registers {
			address, count := address_and_count(rest) or {
				return exception_pdu(function, 3)
			}
			if count < 1 || count > max_read_registers {
				return exception_pdu(function, 3)
			}
			values := s.device.read_holding_registers(address, count) or {
				return exception_pdu(function, 4)
			}
			if values.len != count {
				return exception_pdu(function, 4)
			}
			return registers_pdu(function, values)
		}
		fc_read_input_registers {
			address, count := address_and_count(rest) or {
				return exception_pdu(function, 3)
			}
			if count < 1 || count > max_read_registers {
				return exception_pdu(function, 3)
			}
			values := s.device.read_input_registers(address, count) or {
				return exception_pdu(function, 4)
			}
			if values.len != count {
				return exception_pdu(function, 4)
			}
			return registers_pdu(function, values)
		}
		fc_write_single_coil {
			address, value := address_and_count(rest) or {
				return exception_pdu(function, 3)
			}
			if value != 0 && value != 0xff00 {
				return exception_pdu(function, 3)
			}
			s.device.write_coils(address, [value == 0xff00]) or {
				return exception_pdu(function, 4)
			}
			return pdu[..5].clone()
		}
		fc_write_single_register {
			address, value := address_and_count(rest) or {
				return exception_pdu(function, 3)
			}
			s.device.write_registers(address, [u16(value)]) or {
				return exception_pdu(function, 4)
			}
			return pdu[..5].clone()
		}
		fc_write_multiple_coils {
			if rest.len < 5 {
				return exception_pdu(function, 3)
			}
			address := u16(rest[0]) << 8 | u16(rest[1])
			count := int(u16(rest[2]) << 8 | u16(rest[3]))
			byte_count := int(rest[4])
			if count < 1 || count > max_write_bits || byte_count != (count + 7) / 8
				|| rest.len != 5 + byte_count {
				return exception_pdu(function, 3)
			}
			bits := unpack_bits(rest[5..5 + byte_count], count)
			s.device.write_coils(address, bits) or {
				return exception_pdu(function, 4)
			}
			return pdu[..5].clone()
		}
		fc_write_multiple_registers {
			if rest.len < 5 {
				return exception_pdu(function, 3)
			}
			address := u16(rest[0]) << 8 | u16(rest[1])
			count := int(u16(rest[2]) << 8 | u16(rest[3]))
			byte_count := int(rest[4])
			if count < 1 || count > max_write_registers || byte_count != count * 2
				|| rest.len != 5 + byte_count {
				return exception_pdu(function, 3)
			}
			values := registers_from_bytes(rest[5..5 + byte_count])
			s.device.write_registers(address, values) or {
				return exception_pdu(function, 4)
			}
			return pdu[..5].clone()
		}
		else {
			return exception_pdu(function, 1)
		}
	}
}
