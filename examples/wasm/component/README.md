# WebAssembly component

`greeter.v` implements the functions of the world in `greeter.wit`. Build it as a component, here
from this directory:

```sh
v -b wasm -component -wit greeter.wit -o greeter.wasm greeter.v
```

Any host with Component Model support can call it with typed values. With the
[`wasmtime`](https://pypi.org/project/wasmtime/) package of Python:

```python
from wasmtime import Engine, Store
from wasmtime.component import Component, Linker

engine = Engine()
store = Store(engine)
component = Component.from_file(engine, 'greeter.wasm')
instance = Linker(engine).instantiate(store, component)

for name, argument in [('add-one', 41), ('greet', 'V')]:
    func = instance.get_func(store, name)
    print(func(store, argument))
    func.post_return(store)
```

It prints:

```
42
Hello, V!
```

See [doc/wasm.md](../../../doc/wasm.md#components) for the supported types and the limits.
