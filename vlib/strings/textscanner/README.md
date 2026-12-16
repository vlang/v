## Description

`strings.textscanner` provides `TextScanner`, a cursor over a string for
hand-written parsers.

`textscanner.new(input)` creates a scanner. `next()` returns the next byte and
advances. `peek()`, `peek_n(n)`, `peek_u8()` and `peek_n_u8(n)` look ahead,
while `peek_back()` looks behind. None of these peek methods moves the cursor.

`skip()` and `skip_n(n)` advance the cursor. `back()` and `back_n(n)` move it
backwards. `remaining()` reports the number of bytes left, and `pos` is the
current byte offset.

```v
import strings.textscanner

fn main() {
	mut ss := textscanner.new('hello world')
	assert ss.peek_u8() == `h`
	ss.skip_n(6)
	assert ss.remaining() == 5
	assert ss.peek_u8() == `w`
	_ := ss.next()
}
```
