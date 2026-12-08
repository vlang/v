## Description

`time.misc` provides `random()`, which returns a random `time.Time` in the
past: between the Unix epoch and the moment the program started. It is useful
for tests and fixtures that need arbitrary timestamps.

```v
import time.misc

fn main() {
	t := misc.random()
	assert t.unix() >= 0
	println(t)
}
```
