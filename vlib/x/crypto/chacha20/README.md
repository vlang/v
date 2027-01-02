# chacha20

This module moved to `crypto.chacha20`. The old path is deprecated: it still works, but the compiler
prints a notice for it. Switch before 2027-06-30.

To switch, change the import. The names, arguments and results are the same:

```
import x.crypto.chacha20                                    // before
import crypto.chacha20                                      // after
```

`Cipher` is a separate type in each module, so a cipher from one path does not fit where the other
is expected. `Options` and `State` are the same type in both.
