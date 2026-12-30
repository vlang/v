## Description

`os.notify` watches file descriptors for readiness events using the
platform's native mechanism. `notify.new() !FdNotifier` creates a notifier,
`add(fd, events, flags...)`, `modify` and `remove` register descriptors,
`wait(timeout)` blocks until an event arrives or the timeout expires and
returns `[]FdEvent`, and `close()` releases the notifier.
`wait(time.infinite)` blocks until an event arrives; a zero or negative timeout only
returns the events that are already pending.
A signal can end the wait early with no events, so call it in a loop.

`FdEventType` is a flag enum (`read`, `write`, `peer_hangup`, `exception`,
`error`, `hangup`) and `FdConfigFlags` tunes the registration (`edge_trigger`,
`one_shot`, `wake_up`, `exclusive`). Both have `set`/`clear`/`toggle`/`has`
helpers. A `FdEvent` exposes the `fd` and the `kind` of event.

```v
import os.notify
import time

fn main() {
	mut notifier := notify.new() or { panic(err) }
	events := notifier.wait(10 * time.millisecond)
	println('${events.len} events')
	notifier.close() or { panic(err) }
}
```
