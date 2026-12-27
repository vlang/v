module modbus

import net
import time

// TcpClient is a Modbus TCP master bound to one server.
pub struct TcpClient {
pub:
	address string
	// unit_id is the Modbus unit identifier, the MBAP field that selects a
	// device behind a gateway.
	unit_id u8
mut:
	conn        &net.TcpConn = unsafe { nil }
	transaction u16
	timeout     time.Duration
	reconnect   bool
	closed      bool
}

// new_tcp_client connects to a Modbus TCP server at address (`host:port`).
// After a transport or framing error the next request reconnects without retrying the failed request.
pub fn new_tcp_client(address string, unit_id u8) !&TcpClient {
	mut conn := net.dial_tcp(address)!
	conn.set_read_timeout(default_timeout)
	return &TcpClient{
		address: address
		unit_id: unit_id
		conn:    conn
		timeout: default_timeout
	}
}

// set_timeout sets the socket read timeout.
pub fn (mut c TcpClient) set_timeout(timeout time.Duration) {
	c.timeout = timeout
	if !c.closed && !c.reconnect { c.conn.set_read_timeout(timeout) }
}

// close releases the connection.
pub fn (mut c TcpClient) close() ! {
	if c.closed { return }
	c.closed = true
	if c.reconnect {
		return
	}
	c.conn.close()!
}

// read_exact reads exactly n bytes from conn.
fn read_exact(mut conn net.Connection, n int) ![]u8 {
	mut buf := []u8{cap: n}
	for buf.len < n {
		mut chunk := []u8{len: n - buf.len}
		read := conn.read(mut chunk)!
		if read == 0 {
			return error('modbus: connection closed by peer')
		}
		buf << chunk[..read]
	}
	return buf
}

// request sends one PDU and returns the response PDU without its function
// code, turning exception responses into errors.
fn (mut c TcpClient) request(pdu []u8) ![]u8 {
	if c.closed { return error('modbus: client is closed') }
	validate_request_pdu(pdu)!
	if c.reconnect {
		c.conn = net.dial_tcp(c.address)!
		c.conn.set_read_timeout(c.timeout)
		c.reconnect = false
	}
	c.transaction = if c.transaction == 0xffff { u16(1) } else { c.transaction + 1 }
	body := c.exchange(pdu) or {
		// A late response or a partial frame cannot be reused by a subsequent request.
		c.conn.close() or {}
		c.reconnect = true
		return err
	}
	return response_data(pdu, body)
}

fn (mut c TcpClient) exchange(pdu []u8) ![]u8 {
	transaction := c.transaction
	c.conn.write(build_mbap(transaction, c.unit_id, pdu))!
	header := read_exact(mut c.conn, 7)!
	mbap := parse_mbap(header)!
	if mbap.protocol != 0 {
		return err_bad_protocol
	}
	if mbap.transaction != transaction {
		return err_transaction_mismatch
	}
	if mbap.unit != c.unit_id {
		return error('modbus: response unit id does not match')
	}
	return read_exact(mut c.conn, int(mbap.length) - 1)
}

// read_coils reads count coils starting at address (function 1).
pub fn (mut c TcpClient) read_coils(address u16, count int) ![]bool {
	if count < 1 || count > max_read_bits {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_coils, address, count))!
	return unpack_bits(data[1..], count)
}

// read_discrete_inputs reads count discrete inputs starting at address
// (function 2).
pub fn (mut c TcpClient) read_discrete_inputs(address u16, count int) ![]bool {
	if count < 1 || count > max_read_bits {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_discrete_inputs, address, count))!
	return unpack_bits(data[1..], count)
}

// read_holding_registers reads count holding registers starting at address
// (function 3).
pub fn (mut c TcpClient) read_holding_registers(address u16, count int) ![]u16 {
	if count < 1 || count > max_read_registers {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_holding_registers, address, count))!
	return registers_from_bytes(data[1..])
}

// read_input_registers reads count input registers starting at address
// (function 4).
pub fn (mut c TcpClient) read_input_registers(address u16, count int) ![]u16 {
	if count < 1 || count > max_read_registers {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_input_registers, address, count))!
	return registers_from_bytes(data[1..])
}

// write_single_register writes one holding register (function 6).
pub fn (mut c TcpClient) write_single_register(address u16, value u16) ! {
	mut pdu := []u8{cap: 5}
	pdu << fc_write_single_register
	pdu << u16_bytes(address)
	pdu << u16_bytes(value)
	c.request(pdu)!
}

// write_multiple_registers writes values starting at address (function 16).
pub fn (mut c TcpClient) write_multiple_registers(address u16, values []u16) ! {
	if values.len < 1 || values.len > max_write_registers {
		return err_invalid_count
	}
	mut pdu := []u8{cap: 6 + values.len * 2}
	pdu << fc_write_multiple_registers
	pdu << u16_bytes(address)
	pdu << u16_bytes(u16(values.len))
	pdu << u8(values.len * 2)
	pdu << registers_to_bytes(values)
	c.request(pdu)!
}

// write_single_coil writes one coil (function 5).
pub fn (mut c TcpClient) write_single_coil(address u16, value bool) ! {
	mut pdu := []u8{cap: 5}
	pdu << fc_write_single_coil
	pdu << u16_bytes(address)
	pdu << if value { u16_bytes(0xff00) } else { u16_bytes(0) }
	c.request(pdu)!
}

// write_multiple_coils writes bits starting at address (function 15).
pub fn (mut c TcpClient) write_multiple_coils(address u16, bits []bool) ! {
	if bits.len < 1 || bits.len > max_write_bits {
		return err_invalid_count
	}
	packed := pack_bits(bits)
	mut pdu := []u8{cap: 6 + packed.len}
	pdu << fc_write_multiple_coils
	pdu << u16_bytes(address)
	pdu << u16_bytes(u16(bits.len))
	pdu << u8(packed.len)
	pdu << packed
	c.request(pdu)!
}
