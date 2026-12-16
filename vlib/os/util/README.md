## Description

`os.util` extends the `os` module with process helpers.

- `exec_with_timeout(args, timeout) ?os.Result` runs a command from a literal
  argument array. The timeout is in milliseconds; when it elapses the function
  returns `none` and the child process is not terminated.
- `execute_with_timeout(cmd, timeout) ?os.Result` runs a shell command string.
  It is deprecated, because the string can allow shell injection.

```v
import os.util

fn main() {
	if res := util.exec_with_timeout(['echo', 'hello'], 5000) {
		println(res.output)
	}
}
```
