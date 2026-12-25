# gpio

`x.gpio` gives access to GPIO lines through the Linux GPIO character device
(`/dev/gpiochipN`) using the v2 ABI from `<linux/gpio.h>`.
Compiling it needs the kernel headers of Linux 5.10 or newer.

The module is implemented for Linux only. On every other platform the same
public functions exist but return:
`gpio: only the Linux GPIO character device is supported`.

## API

| Function | Description |
| --- | --- |
| `open_chip(path string) !&Chip` | Open a GPIO character device such as `/dev/gpiochip0`. |
| `(mut c Chip) request_line(config LineConfig) !&Line` | Request a line. |
| `(mut l Line) get() ![]bool` | Read the logical value of the line. |
| `(mut l Line) set(values []bool) !` | Drive an output line; exactly one value is expected. |
| `(mut l Line) wait_event(timeout time.Duration) !LineEvent` | Wait for an edge event. |
| `(mut l Line) close() !` | Release the line. |
| `(mut c Chip) close() !` | Release the chip. |

`wait_event` takes a `time.Duration`: a negative timeout waits forever, zero
polls once, and a positive one waits that long.

`LineConfig` is a params struct:

```text
gpio.LineConfig{offset: 17, direction: .output, initial_value: true}
```

It carries `offset`, `direction`, `edge`, `bias`, `active_low` and
`initial_value`. Edge detection requires an input line; `request_line` rejects
the combination before calling the kernel.

## Status

- The pure-V model (enums, flag encoding, validation, event-id mapping and
  timeout conversion) is unit tested on a Windows host.
- The Linux implementation is compile checked by generating Linux C and
  building it with gcc under WSL.
- No GPIO hardware was available, so requesting lines and the line I/O calls
  (`get`, `set`, `wait_event`) have not been exercised at run time.
