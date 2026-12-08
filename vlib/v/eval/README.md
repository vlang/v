# Eval backend

The eval backend executes the checked flat AST directly:

```sh
./v -b eval run program.v argument
```

When building a compiler with a limited set of backends, include eval with
`./v -compile-backend eval self`.

## References

Runtime evaluation preserves the identity of addressed local variables, globals, and struct
fields. Assigning through a pointer updates the original storage, and later assignments to the
variable are visible through its pointers. Locals returned by reference retain their storage.
Pointer fields default to nil, so recursive structures do not recursively initialize their
pointees. Nil pointers are distinct from absent options.

Pointer receivers and mutable arguments share addressed storage. A pointer to a struct or an
array can be used to update its fields or elements. Pointer equality compares storage identity.
Typed pointers can round-trip through `voidptr` without losing their original pointee type.

The interpreter reports an error for nonzero integer-to-pointer conversion, incompatible pointer
reinterpretation, pointer arithmetic, and addresses of array or map elements. Array and map
element allocations do not yet have independent address identities in the evaluator.

Mutable calls can temporarily borrow array or map elements; escaping those borrows is rejected.
Rebinding or resizing a container through another alias while an element is borrowed is not yet
modeled correctly. Independent allocation identity is needed to support that case.

## Generics

Runtime calls bind explicit and inferred generic arguments. Bindings carry through nested calls,
generic struct fields and defaults, receiver methods, and closures. The evaluator uses declared
argument types where available, including integer widths and imported type aliases.

## Program arguments

The CLI forwards arguments after `run program.v` to the interpreted program's `os.args`. Its
first entry identifies the source input. Flags after the input belong to the interpreted program.

Embedding callers can provide their own arguments before execution:

```v
import v.eval

fn main() {
	mut runner := eval.create()
	runner.set_script_args(['example.v', 'input.v'])
	runner.run_text('import os\nfn main() { println(os.args[1]) }') or { panic(err) }
	assert runner.stdout() == 'input.v\n'
}
```

`set_script_args` copies its input and retains it across runs. Each run starts with a fresh copy
of that configuration, available during global initialization as well as `main`. Supplying an
empty array explicitly gives the program an empty `os.args`.

## Self-hosting status

Managed references, runtime generic bindings, and program arguments are prerequisites for
interpreting the V compiler. They do not yet make the full compiler self-host under eval.
The compiler also needs native runtime operations, including its C-backed atomics, raw-memory
tables, and operating-system interfaces, which this backend does not implement.

This command exercises the compiler through eval with its arena allocator disabled:

```sh
./v -no-parallel -no-prealloc -gc none -b eval run vlib/v/v.v \
  -no-parallel -no-prealloc -gc none -o /tmp/v-eval-self.c vlib/v/v.v
```

A successful self-host check must produce compiler output and then build and run the resulting
compiler. The focused evaluator tests cover the language features above; they do not establish
that end-to-end result.

Compile-time evaluation through vmeta continues to reject pointer operations and host operations.
Pointer type and layout queries remain available there.
