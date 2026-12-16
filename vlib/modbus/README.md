# modbus

Modbus TCP (specification V1.1b3) and Modbus RTU (serial line) client, plus a
Modbus TCP server.

Modbus is the request/response protocol most industrial devices speak. A
function code selects a table (coils, discrete inputs, holding registers or
input registers) and an address range inside it. Over TCP the PDU travels in
an MBAP header with a transaction id; over a serial line Modbus RTU wraps the
same PDU between a unit id and a CRC16.

## Client

Both clients check the unit ID and reject read replies with the wrong byte count.
For writes they check the echoed address and value or quantity. RTU broadcasts
have no reply.

```v ignore
import modbus

mut client := modbus.new_tcp_client('192.168.1.10:502', 1)!
registers := client.read_holding_registers(0, 4)!
client.write_single_register(0, 1234)!
client.write_multiple_coils(0, [true, false, true])!
client.close()!
```

## RTU client

```v ignore
import modbus
import serial
import time

mut client := modbus.new_rtu_client('COM3', serial.PortConfig{
	baud_rate: 9600
	read_timeout: 500 * time.millisecond
}, 1)!
registers := client.read_holding_registers(0, 4)!
client.write_single_register(0, 1234)!
client.close()!
```

`RtuClient` has the same operations as `TcpClient`. Unit id 0 is a broadcast:
write requests are sent without waiting for a response, and reads on a
broadcast fail before sending a frame. Exception responses become errors, like the TCP client.
`read_timeout` in the port config bounds each response read; when it is zero,
`modbus.default_timeout` (5 s) is used.

## RTU framing helpers

```v ignore
pub fn crc16(data []u8) u16
pub fn build_rtu_frame(unit u8, pdu []u8) []u8
pub fn parse_rtu_frame(frame []u8) !(u8, []u8)
pub fn inter_frame_delay(baud_rate int) time.Duration
```

- `crc16` is the Modbus CRC16: reflected polynomial `0xA001`, initial value
  `0xFFFF`.
- `build_rtu_frame` returns unit id + PDU + CRC, CRC low byte first; an ADU is
  at most 256 bytes.
- `parse_rtu_frame` validates the length and CRC and returns the unit id and
  PDU.
- `inter_frame_delay` returns the minimum silence between frames (3.5 character
  times, at least 1750 us above 19200 baud).

## Server

```v ignore
import modbus

struct Sensors {
mut:
	registers []u16
}

fn (mut s Sensors) read_holding_registers(start u16, count int) ![]u16 {
	return s.registers[start..start + count]
}

// ... the other Device methods ...

mut server := modbus.new_tcp_server('0.0.0.0:502', &Sensors{})!
server.serve()!
```

`Device` is the datastore interface; a gateway implements it once and exposes
its state over Modbus. Exception responses map device errors to exception 4,
malformed requests to 3 and unknown functions to 1. The server rejects incomplete
or oversized writes before calling the device.

## Status

No serial hardware was available while developing the RTU support. The CRC,
framing and client request/response logic are covered by tests using an
in-memory transport; real serial line I/O is not validated.
