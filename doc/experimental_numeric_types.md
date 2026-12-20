# Distinct numeric types

Compile with `v -d experimental_distinct file.v`. The experimental `distinct` modifier
gives a numeric alias its own identity in scalar calls, assignments, returns and binary
operations. Use an explicit conversion when changing units or extracting the base value.

```v ignore
type Meters = distinct f64
type Seconds = distinct f64

fn speed(distance Meters, elapsed Seconds) f64 {
	return f64(distance) / f64(elapsed)
}

fn main() {
	assert speed(Meters(30), Seconds(2)) == 15
}
```

Swapping the arguments to `speed` is a compile error. Storage uses the underlying numeric
type. The modifier adds no range checks. Ordinary aliases retain their conversion rules.
