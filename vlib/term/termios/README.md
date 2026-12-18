## Description

`term.termios` exposes POSIX terminal attributes for interactive terminal
programs: `tcgetattr(fd, mut termios)` reads the current state,
`tcsetattr(fd, optional_actions, mut termios)` applies it, and `ioctl` wraps
the underlying system call. `set_state(fd, termios)` applies the state
immediately to the given descriptor. `Termios` mirrors the C struct (`c_iflag`,
`c_oflag`, `c_cflag`, `c_lflag`, `c_line`, `c_cc`, input and output speeds).

Flags are `TcFlag` values that can be combined with `flag(value)` and
`invert(value)`, and convenience methods such as `Termios.disable_echo()`
adjust common settings.

It targets POSIX terminals and is only available on Unix-like systems.
