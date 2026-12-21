# Named arguments, enum indices and range matches

For a direct call, you can name every argument. This works for public functions
in imported modules too. For instance methods on record parameters and locals,
name the arguments following the receiver, as in `point.move(y: 2, x: 1)`.
With `import units as u`, write `u.move(y: 2, x: 1)`.
Use the same qualifier for enum array types and members, as in `[u.Color]int{}`
and `counts[u.Color.green]`.
For example, `move(y: 2, x: 1)` passes 1 to
`x` and 2 to `y`. Expressions are evaluated in parameter order. Bind side effects to
locals before the call. When the first name is a field of a trailing
struct and all earlier parameters are optional, V keeps the short struct syntax.
This also applies when the field and the final parameter have the same name.

For `enum Color { red green blue }`, declare `mut counts := [Color]int{}` and use
`counts[Color.green]` or `counts[.green]`. Use dense enums with implicit
values. You can use the same syntax in function parameters, return types and
record fields. Index with members, enum parameters or locals initialized by an enum member.
The compiler lowers the array length to the number of members. Arrays indexed by
different enums of equal length still have the same underlying fixed array type.

```v
enum Color {
	red
	green
	blue
}

fn read(counts [Color]int, key Color) int {
	return counts[key]
}

fn main() {
	mut counts := [Color]int{}
	counts[.green] = 7
	assert read(counts, .green) == 7
}
```

A match on a range parameter or a local initialized by
conversion must cover its inclusive bounds or include an else branch. For a 0 through 100
range, `0...49` and `50...100` cover all values. Only decimal patterns count toward coverage.

Use `for i in Percent.range` to iterate from `Percent.min` through `Percent.max`, inclusive.
The loop requires one immutable variable and a maximum below `max_int` so that the
exclusive endpoint fits in an int.
