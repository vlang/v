# x.can

`x.can` is a small CAN (Controller Area Network) module: a platform
independent frame model and codec, plus a Linux SocketCAN transport.

```v
import time
import x.can

fn main() {
	mut bus := can.open('can0') or {
		eprintln('cannot open CAN bus: ${err}')
		return
	}
	defer {
		bus.close() or {}
	}
	bus.set_read_timeout(100 * time.millisecond)
	bus.send(can.CanFrame{
		id:   0x123
		data: [u8(1), 2, 3]
	}) or {
		eprintln('send failed: ${err}')
		return
	}
	frame := bus.receive() or {
		eprintln('receive failed: ${err}')
		return
	}
	println('0x${frame.id:x}: ${frame.data}')
}
```

## Frames

`CanFrame` is a classic CAN frame:

| field      | meaning                                                |
| ---------- | ------------------------------------------------------ |
| `id`       | arbitration id, without the SocketCAN flag bits         |
| `extended` | 29-bit extended id instead of the 11-bit standard id     |
| `remote`   | remote transmission request                             |
| `error`    | error frame                                             |
| `data`     | payload, at most 8 bytes for classic CAN                 |

`CanFrame.can_id()` packs the id with the SocketCAN flag bits
(`CAN_EFF_FLAG`, `CAN_RTR_FLAG`, `CAN_ERR_FLAG`) and `frame_from_can_id()`
unpacks it, applying `CAN_ERR_MASK`, `CAN_EFF_MASK` or `CAN_SFF_MASK` as appropriate.
`CanFrame.validate()` rejects ids above `0x7FF` (standard) or `0x1FFFFFFF`
(extended or error), and payloads longer than 8 bytes.

## Transport

| function                              | meaning                              |
| ------------------------------------- | ------------------------------------ |
| `open(ifname string) !&Bus`            | open a raw SocketCAN socket          |
| `Bus.send(frame CanFrame) !`           | validate and write one frame         |
| `Bus.receive() !CanFrame`              | read one frame                       |
| `Bus.set_read_timeout(d time.Duration)` | kernel receive timeout (0 disables)  |
| `Bus.close() !`                        | close the socket                     |

Only Linux SocketCAN is implemented (`can_linux.c.v`). On other platforms
`can_default.c.v` provides the same API and `open` returns
`can: only Linux SocketCAN is supported`, so importing code still compiles.

## Testing limits

The frame codec is unit tested everywhere. The transport needs a Linux host
with a CAN interface (`can0`, `vcan0`, ...) and actual bus traffic, which the
development environment used for this module did not have: the C interop was
only compile-checked against the real Linux headers, not exercised at
runtime.