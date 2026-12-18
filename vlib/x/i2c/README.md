# `x.i2c`

Linux I2C access for V, on top of `/dev/i2c-N` adapters and the `I2C_RDWR` ioctl.

The module is experimental, like the other `x` modules, and its API may change.

## Usage

```v ignore
import x.i2c

mut bus := i2c.open('/dev/i2c-1')!
defer {
	bus.close() or {}
}

chip := u8(0x50)
// Read the chip id from register 0x00.
id := bus.read_reg(chip, 0x00, 1)!
// Write two bytes to register 0x10.
bus.write_reg(chip, 0x10, [u8(0x01), u8(0x02)])!
// One combined transaction: write a register, then read 4 bytes.
raw := bus.transfer(chip, [u8(0x20)], 4)!
```

`transfer` maps to a single `I2C_RDWR` ioctl containing one write message
and/or one read message, so a write followed by a read is one combined
transaction with a repeated START, not two separate ones. `read_reg` and
`write_reg` are built on top of it.

## API

| Function | Description |
| --- | --- |
| `open(path string) !&Bus` | Open an adapter such as `/dev/i2c-1`. |
| `(mut b Bus) transfer(address u8, write []u8, read_len int) ![]u8` | One combined write/read transaction. |
| `(mut b Bus) read_reg(address u8, reg u8, len int) ![]u8` | Write `reg`, then read `len` bytes. |
| `(mut b Bus) write_reg(address u8, reg u8, data []u8) !` | Write `reg` followed by `data`. |
| `(mut b Bus) close() !` | Close the adapter. |
| `validate_address(address u8) !` | Check a 7-bit address. |

## Addresses

Only 7-bit addresses are supported. `0x00..0x02` are reserved for special
purposes and `0x78..0x7f` select 10-bit addressing, so the accepted range is
`0x03..0x77`. Reserved addresses are rejected with a descriptive error before
any I/O happens.

## Platform support

Only Linux is implemented (`i2c_linux.c.v`). On every other platform `open`
returns an error such as
`i2c: only Linux /dev/i2c-N devices are supported` (`i2c_default.c.v`).

## Limitations and testing

- Reading usually requires membership in the `i2c` group or equivalent
  permissions on the device node.
- Message lengths are limited to 65535 bytes by the kernel's `i2c_msg` length
  field.
- There is no I2C hardware available in CI, so runtime bus I/O is not tested.
  The tests cover address validation, transfer length configuration and the
  error paths, and the generated Linux C is checked by compiling it.
