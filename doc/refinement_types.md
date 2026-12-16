# Refinement types

A refinement type is an integer alias restricted to a range of values:

```v
@[range: '1..10']
type Port = u16
```

The attribute is opt-in and erased at runtime: a `Port` has the same
representation as its base type. The range is checked by the compiler where a
value is known, and by a checked constructor where it is not.

## Range syntax

The value is an inclusive range, an open range, or `nonzero`:

- `lo..hi` - both bounds included.
- `lo..<hi` - the upper bound excluded.
- `lo<..hi` - the lower bound excluded.
- `nonzero` - every value except zero.

Bounds are decimal integers with an optional sign and `_` separators. Both
signed and unsigned bases are supported, up to 64 bits. Named bounds such as
`max_u32` are not accepted.

## Rules

- The base must be an integer type, directly or through an alias chain.
- A refined alias of a refined alias must narrow the base range: `Outer` may
  not accept values its `Inner` base rejects.
- A direct cast, struct field, array element or map value may not introduce a
  value outside the range. Implicit zero values are rejected when zero is
  outside the range, so `[]Port{len: n}` needs `init:` and a map read needs
  `or {}` or an `if` guard.
- A generic call that binds a refined type to a parameter the callee casts to
  is rejected; cast through the constructor instead.

## Checking unchecked input

Use a `from` constructor to validate a value at runtime:

```v
@[range: '1..10']
type Port = u16

fn Port.from(value u16) !Port {
	if value < 1 || value > 10 {
		return error('bad port')
	}
	return Port(value)
}

fn main() {
	port := Port.from(7)!
	println(port)
}
```

`Port.from(11)` returns an error instead of an out-of-range value.

## What the compiler accepts

```v
@[range: '1..10']
type Port = u16

fn Port.from(value u16) !Port {
	if value < 1 || value > 10 {
		return error('bad port')
	}
	return Port(value)
}

fn main() {
	literal := Port(5)
	checked := Port.from(7)!
	empty := []Port{}
	ports := []Port{len: 2, init: Port(3)}
	mut by_key := map[string]Port{}
	by_key['x'] = Port(2)
	guarded := by_key['x'] or { Port(1) }
	println('${literal} ${checked} ${empty.len} ${ports.len} ${guarded}')
}
```

A computed value that cannot be proven in range is rejected:

```
fn convert(value u16) Port {
	return Port(value) // error: cannot cast `u16` to `Port`; use `Port.from(value)!`
}
```

## The unsafe escape

As everywhere in V, `unsafe` states that the programmer checked the property.
It bypasses the refinement check at that expression and should be documented
where it is used:

```v okfmt
fn bypass(value u16) Port {
	return unsafe { Port(value) }
}
```

## Limitations

- Ranges are simple bounds; there are no arbitrary predicates, dependent
  types or theorem proving.
- Validation happens at construction from unchecked input. Once a value has
  the refined type, later checks are not repeated at runtime.
- The generic-instantiation guard covers direct casts with explicit type
  arguments; inferred type arguments and casts reached through another
  generic call are not covered yet.
