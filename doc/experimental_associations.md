# Named arguments, enum indices and range matches

Compile a single main file with `-d experimental_associations`. For direct calls to functions
declared in that file, name every argument. For example, `move(y: 2, x: 1)` passes 1 to
`x` and 2 to `y`. Expressions are evaluated in parameter order. Bind side effects to
locals before the call. Single-argument struct shorthand retains its existing meaning
when the field name differs from the parameter.

For `enum Color { red green blue }`, declare `mut counts := [Color]int{}` and use
`counts[Color.green]` or `counts[.green]`. This prototype handles dense enums with implicit
values on directly initialized local arrays. Index with members, enum parameters or locals
initialized by an enum member.

With `-d experimental_ranges`, a match on a range parameter or a local initialized by
conversion must cover its inclusive bounds or include an else branch. For a 0 through 100
range, `0...49` and `50...100` cover all values. Only decimal patterns count toward coverage.

Use `for i in Percent.range` to iterate from `Percent.min` through `Percent.max`, inclusive.
The loop requires one immutable variable and a maximum below `max_int` so that the
exclusive endpoint fits in an int.
