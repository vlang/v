## Description

`rand.config` holds the `@[params]` configuration structs of the `rand`
module:

- `PRNGConfigStruct{seed_ []u32}` configures a new instance of the default
  RNG, as accepted by `rand.new_default`.
- `NormalConfigStruct{mu, sigma}` sets the mean and standard deviation for
  normal-distribution sampling.
- `ShuffleConfigStruct{start, end}` limits a shuffle to a range of an array.
  `validate_for(array)` checks the range against the array and returns an
  error when it is invalid.

```v
import rand.config

fn main() {
	data := [1, 2, 3, 4, 5]
	config.ShuffleConfigStruct{
		start: 1
		end:   4
	}.validate_for(data) or { panic(err) }
}
```
