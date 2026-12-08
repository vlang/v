## Description

`time.tzdata` embeds the IANA time zone database (`zoneinfo.zip`) in the
binary and registers it as a zoneinfo loader at startup. Programs that use
named time zones then work on systems without a time zone database, such as
Windows, or with an incomplete one.

The module has no public API; import it for its side effect, using `as _`
when nothing from it is referenced directly.

```v
import time
import time.tzdata as _

fn main() {
	println(time.now())
}
```
