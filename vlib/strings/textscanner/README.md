## Description

`strings.textscanner` provides `TextScanner`, a cursor over a string for
hand-written parsers.

`textscanner.new(input)` creates a scanner. `next()` returns the current
character and advances, `peek()`, `peek_n(n)`, `peek_u8()` and `peek_n_u8(n)`
look ahead, `skip()` and `skip_n(n)` advance, and `back()`, `back_n(n)` and
`peek_back()` move backwards. `remaining()` returns the number of characters
left and `pos` is the current index, always kept in `[0, ilen]`.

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
