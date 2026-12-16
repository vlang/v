# SPI

`spi` talks to Linux SPI devices exposed as `/dev/spidevN.M` character devices,
such as `/dev/spidev0.0`. It supports full-duplex transfers, half-duplex reads
and writes, and configures the mode, bits per word and maximum clock speed when
the device is opened.

Only Linux is supported. On other operating systems `open` returns
`spi: only Linux /dev/spidevN.M devices are supported`.

## Usage

```v
import x.spi

fn main() {
	mut dev := spi.open('/dev/spidev0.0', max_speed_hz: 500_000) or {
		eprintln(err)
		return
	}
	defer {
		dev.close() or {}
	}
	rx := dev.transfer([u8(0x01), u8(0x02)]) or {
		eprintln(err)
		return
	}
	println(rx)
}
```

## Status

The module has no SPI hardware in its test environment, so device I/O
(`open`, `transfer`, `write`, `read` and `close` on a real device) is not
validated at runtime. The pure-V parts (mode values and config validation) are
covered by unit tests, and the Linux implementation is compile-checked against
`<linux/spi/spidev.h>`.
