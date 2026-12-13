# Range expressions

Use a range in a `for in` loop, a slice, a `match` pattern or a membership check.
Assigning a range to a variable or passing it as a function argument produces
`range expression cannot be used as a value`.

To pass a sequence of integers to a function that expects an array, build the array first.

```v
fn main() {
	mut numbers := []int{}
	for i in 0 .. 3 {
		numbers << i
	}
	assert numbers == [0, 1, 2]
}
```
