# Description

The `readline` module lets you await and read user input
from a terminal in an easy and structured manner.

The module provides an easy way to prompt the user for
questions or even make a REPL or an embedded console.

On Unix, `read_char()` returns a `failed to read character` error when input is unavailable.

On Unix, Ctrl+C discards the current line without adding it to history. Both `read_line()` and
`read_line_utf8()` return an `interrupted` error. Ctrl+D returns any text already entered or
an `empty line` error if there is none.

Unix line input accepts `ÿ` (U+00FF) as a character. Ctrl+W deletes the word to the left of the
cursor, including on one-character lines, and has no effect on an empty line.

Home and End (or Ctrl+A and Ctrl+E) move to the start and end of the line, and Ctrl or Alt
(Option on macOS) with Left or Right move by word, for the escape sequences that the common
terminals send for those keys.

On Unix, consecutive Tab presses cycle through matching completions. After navigating history,
moving the cursor or editing the line, the next Tab uses the current line as its prefix.

# Usage:

```v
import readline

mut r := readline.Readline{}
answer := r.read_line('hello: ')!
println(answer)
```

or just:

```v
import readline { read_line }

input := read_line('What is your name: ')!
println('Your name is: ${input}')
```

On Unix terminals, `highlight_callback` can color the line as it's typed. It's called each time the
line is drawn, and returns the text to print, such as the same text with ANSI color codes added:

```v
import readline

mut r := readline.Readline{
	highlight_callback: fn (text string) string {
		return text.replace('select', '\x1b[1mselect\x1b[0m')
	}
}
answer := r.read_line('sql> ')!
println(answer)
```
