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
	println(c.get_text())
}
```
