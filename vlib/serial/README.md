# serial

Cross-platform serial port (UART / COM) access for V.

- **Windows**: the Win32 communications API (`GetCommState` / `SetCommState`,
  `COMMTIMEOUTS`, `ReadFile` / `WriteFile`).
- **POSIX** (Linux, macOS, BSD, ...): `termios` in raw mode.

## Usage

```v
import serial
import time

fn main() {
	run() or { panic(err) }
}

fn run() ! {
	mut port := serial.open('/dev/ttyUSB0', baud_rate: 115200, read_timeout: 100 * time.millisecond)!
	defer {
		port.close() or {}
	}
	mut buf := []u8{len: 256}
	n := port.read(mut buf)!
	port.write(buf[..n])!
	port.flush()!
	port.set_timeout(250 * time.millisecond)
}
```

On Windows a port is a device path such as `COM3`. Ports numbered 10 and above
can be passed as `COM10`; the required `\\.\` device prefix is added
automatically.

## API

```v ignore
pub enum Parity { none, odd, even, mark, space }
pub enum StopBits { one, two }
pub enum FlowControl { none, hardware, software }

@[params]
pub struct PortConfig {
pub mut:
	baud_rate    int = 9600
	data_bits    int = 8
	parity       Parity = .none
	stop_bits    StopBits = .one
	flow_control FlowControl = .none
	read_timeout time.Duration
}

pub fn open(path string, config PortConfig) !&Port
pub fn (mut p Port) read(mut buf []u8) !int
pub fn (mut p Port) write(buf []u8) !int
pub fn (mut p Port) flush() !
pub fn (mut p Port) discard_input() !
pub fn (mut p Port) set_timeout(d time.Duration)
pub fn (mut p Port) close() !
```

`open` rejects a non-positive `baud_rate` and `data_bits` outside 5..8 before
touching the device.

`flush` waits until buffered output has been sent (`tcdrain` on POSIX,
`FlushFileBuffers` on Windows).

`discard_input` drops unread bytes already queued by the driver without affecting output.

## Platform notes

### Baud rates

Windows accepts any positive baud rate the driver supports. On POSIX the rate
must be one of `110, 300, 600, 1200, 2400, 4800, 9600, 19200, 38400, 57600,
115200, 230400`; other values return an error.

### Parity

POSIX `termios` has no portable mark/space parity, so `open` returns an error
for `.mark` and `.space` there. Both work on Windows.

### Read timeouts

- POSIX: a zero timeout sets `VMIN = 1`, `VTIME = 0` (block until at least one
  byte arrives). A positive timeout sets `VMIN = 0` and `VTIME` in 100 ms
  units, rounded up to the next tick and capped at 25.5 seconds. This timer
  starts when the read begins.
- Windows: a zero timeout leaves `COMMTIMEOUTS` blocking (a read waits for the
  whole buffer). A positive timeout returns as soon as a byte arrives or after
  the timeout, whichever comes first. Positive durations round up to whole
  milliseconds, capped at 4,294,967,294 ms.

## Validation status

The module was built and unit-tested on Windows (x64, `-cc gcc`) only:

- No serial hardware was available, so actual port I/O was **not** validated.
  The tests cover configuration validation, error paths, and the pure helpers
  that map configuration to platform constants.
- The POSIX implementation was type-checked and had C code generated for
  `-os linux`; it was not compiled, linked or run on a POSIX system.
