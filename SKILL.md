# V Agent Diagnostics

This guide explains the stable diagnostic codes emitted by the V compiler when
`-agent-errors` is active (or by default under `v mcp`). Each code has an
anchor that `doc_url` points to.

## E_CHECK_UNDEFINED_VAR

The code uses a variable that was never declared in the current scope.

**Resolution:**

Declare the variable before use, or correct the typo in its name.

```v
fn main() {
	y := 10
	x := y
	println(x)
}
```

## E_CHECK_UNDEFINED_IDENT

The identifier does not resolve to any declaration in the current scope.

**Resolution:**

Check the spelling, or add the missing import or declaration.

```v
import os

fn main() {
	println(os.args)
}
```

## E_CHECK_UNKNOWN_TYPE

The named type is not declared or imported in the current scope.

**Resolution:**

Declare or import the type, or correct its name.

```v
struct User {
	name string
}

fn main() {
	u := User{ name: 'Ada' }
	println(u.name)
}
```

## E_CHECK_TYPE_MISMATCH

The value does not match the expected type.

**Resolution:**

Convert the value to the expected type, or change the declaration.

```v
fn main() {
	x := int(1.5)
	println(x)
}
```

## E_PARSER_EXPECTED_TYPE

The parser expected a type name in this position.

**Resolution:**

Replace the token with a valid type name.

```v
struct Foo {
	x int
}
```

## E_PARSER_EXPECTED

The parser expected a different token here.

**Resolution:**

Insert the missing token or remove the unexpected one.

```v
fn main() {
	if true {
		println('ok')
	}
}
```

## E_CHECK_UNUSED

The declaration is never used, which usually indicates dead code or a typo.

**Resolution:**

Remove the declaration, use its value, or discard the value with `_`
(for example `_ := value`). V does not allow a variable name to start
with `_`, so renaming it to `_name` is not a valid fix.

```v
fn main() {
	_ := 1
	println('ok')
}
```

## E_WARNING

A warning diagnostic without a more specific code.

## E_NOTICE

A notice diagnostic without a more specific code.

## E_ERROR

An error diagnostic without a more specific code.