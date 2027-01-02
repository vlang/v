# poly1305

This module moved to `crypto.poly1305`. The old path is deprecated: it still works, but the compiler
prints a notice for it. Switch before 2027-06-30.

To switch, change the import. The names, arguments and results are the same:

```
import x.crypto.poly1305                                    // before
import crypto.poly1305                                      // after
```

`Poly1305` is a separate type in each module, so an instance from one path does not fit where the
other is expected.
