## Description

`clipboard` provides access to the platform's clipboard mechanism.
You can use it to read from the system clipboard, and write to it
from your applications.

On X11 a failed or timed-out paste returns an empty string. The next paste starts a new request.
On Windows a busy clipboard is retried at 5 millisecond intervals, up to five attempts in all.

## Examples

```v
import clipboard

fn main() {
	mut c := clipboard.new()
	defer { c.destroy() }
	println(c.get_text())
}
```

## Clipboard lifetime

`clipboard.new()` returns a pointer. Call `destroy()` when finished to release native resources.
With `-ownership`, use `owner := clipboard.new_owned()` for automatic cleanup at scope exit,
including with `-autofree`. Use `mut cb := owner.get()` to borrow the clipboard. Check
`cb.is_available()` before use. Do not destroy or free the borrowed pointer, or keep it past
the owner's lifetime. Finish all operations before dropping the owner. On X11, dropping the
owner stops the listener and closes the display, so it can no longer serve copied text.
