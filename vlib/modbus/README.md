# modbus

Modbus TCP (specification V1.1b3) client and server.

Modbus is the request/response protocol most industrial devices speak. A
function code selects a table (coils, discrete inputs, holding registers or
input registers) and an address range inside it. Over TCP the PDU travels in
an MBAP header with a transaction id.

## Client

```v ignore
import modbus

mut client := modbus.new_tcp_client('192.168.1.10:502', 1)!
registers := client.read_holding_registers(0, 4)!
client.write_single_register(0, 1234)!
client.write_multiple_coils(0, [true, false, true])!
client.close()!
```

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
malformed requests to 3 and unknown functions to 1. Modbus RTU over serial is
not implemented yet.

The client checks the unit ID, read byte counts and write echoes against each request.
The server rejects incomplete or oversized writes before calling the device.
