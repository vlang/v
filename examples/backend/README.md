# External backend examples

`ext_c_backend.v` is a reference implementation of the external backend
protocol used by `v -b ext:<command>`.

The compiler still generates C; the external command replaces only the final
C compile/link step. It receives these arguments:

```
--c <file.c> --cc <c compiler> --os <target os> --arch <target arch> --emit <exe|object> --out <artifact path>
```

`--emit object` is used for `-is_o` or an output ending in `.o`; `exe` is used
otherwise. The command must exit 0 and write a non-empty artifact to `--out`,
or the build fails with a compilation error.

Everything after `ext:` is one executable path, trimmed. It is not a shell
command line: arguments cannot be appended there. Build the reference backend
and pass its path:

```
v -o ext_c_backend examples/backend/ext_c_backend.v
v -b ext:./ext_c_backend -cc gcc examples/hello_world.v
```

On Windows the executable needs its `.exe` suffix, for example
`-b ext:ext_c_backend.exe`.

See `doc/backends.md` for the protocol, versioning and security notes.
