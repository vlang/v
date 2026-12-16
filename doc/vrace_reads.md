# Read barriers for the V-native race detector

The C backend supplies some automatic access annotations to the
[experimental runtime](vrace.md) under `-d vrace`. See
[#33387](https://github.com/vlang/v/issues/33387)
for the remaining work.

## What gets recorded

- Selected string and array header reads use `vrace_readrange`. A temporary pointer keeps the
  original storage address and avoids repeating the evaluation of an index expression.
- Blank reads such as `_ = box.value` report addressable storage. The compiler checks array
  indexing separately because a map lookup or overloaded index can return a temporary.
- Assignments and standalone increments and decrements record writes to simple variables and
  field paths. A separate hook before a write must never execute an index or a call twice.
- Channels, wait groups, mutexes, read-write locks and semaphores supply some synchronization
  annotations. Try-lock paths and thread creation and join need further coverage.

The compiler excludes runtime and synchronization internals from automatic access hooks to
avoid recursive reporting. Manual hooks remain available.

## Limits and testing

General scalar reads, map lookups and writes through computed addresses can escape detection.
The fixed shadow table can also evict access history. A quiet run cannot establish race freedom.

The string test in `vlib/builtin/vrace_test.v` records a write from another thread without
mutating the data. The worker finishes before the string is passed by value. Since the detector
does not yet model join, it should report the unordered header read. This avoids a timing
dependency and a concurrent read of a changing string. A separate regression counts calls
to an index expression used for an increment.
