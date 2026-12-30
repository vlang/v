# module main


## Contents
- [draw](#draw)
- [Buttons.from](#buttonsfrom)
- [Buttons.zero](#buttonszero)
- [Buttons](#buttons)
  - [Buttons.is_empty](#buttonsis_empty)
  - [Buttons.has](#buttonshas)
  - [Buttons.all](#buttonsall)
  - [Buttons.set](#buttonsset)
  - [Buttons.set_all](#buttonsset_all)
  - [Buttons.clear](#buttonsclear)
  - [Buttons.clear_all](#buttonsclear_all)
  - [Buttons.toggle](#buttonstoggle)
  - [Buttons.press](#buttonspress)
- [Options](#options)

## draw
```v
@[deprecated: 'use pub fn paint instead of <b>draw</b> & co']
@[deprecated_after: '2999-01-01']
fn draw(opts Options)
```

draw is shown with the attributes above its signature.

[[Return to contents]](#contents)

## Buttons.from
```v
fn Buttons.from[W](input W) !Buttons
```

from returns the `Buttons` value of an integer or of a field name, or an error if there is none.

[[Return to contents]](#contents)

## Buttons.zero
```v
fn Buttons.zero() Buttons
```

zero returns a `Buttons` value with no flags set.

[[Return to contents]](#contents)

## Buttons
```v
@[flag]
enum Buttons {
	left
	right
}
```

Buttons are flags for the mouse buttons.

[[Return to contents]](#contents)

## Buttons.is_empty
```v
fn (e &Buttons) is_empty() bool
```

is_empty returns true if no flags are set.

[[Return to contents]](#contents)

## Buttons.has
```v
fn (e &Buttons) has(flag Buttons) bool
```

has returns true if any of the flags in `flag` are set.

[[Return to contents]](#contents)

## Buttons.all
```v
fn (e &Buttons) all(flag Buttons) bool
```

all returns true if all the flags in `flag` are set.

[[Return to contents]](#contents)

## Buttons.set
```v
fn (mut e Buttons) set(flag Buttons)
```

set sets the flags in `flag`.

[[Return to contents]](#contents)

## Buttons.set_all
```v
fn (mut e Buttons) set_all()
```

set_all sets all the flags.

[[Return to contents]](#contents)

## Buttons.clear
```v
fn (mut e Buttons) clear(flag Buttons)
```

clear clears the flags in `flag`.

[[Return to contents]](#contents)

## Buttons.clear_all
```v
fn (mut e Buttons) clear_all()
```

clear_all clears all the flags.

[[Return to contents]](#contents)

## Buttons.toggle
```v
fn (mut e Buttons) toggle(flag Buttons)
```

toggle flips the flags in `flag`.

[[Return to contents]](#contents)

## Buttons.press
```v
@[inline]
fn (b Buttons) press()
```

press is a method with an attribute.

[[Return to contents]](#contents)

## Options
```v
@[params]
struct Options {
pub:
	width int
}
```

Options are the options for `draw`.

[[Return to contents]](#contents)

#### Powered by vdoc.
