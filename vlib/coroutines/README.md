# Coroutines

`-use-coroutines` enables the experimental Photon scheduler for the C backend on
macOS and Linux. A detached `go work()` queues work on the scheduler's OS thread.
Call `coroutines.sleep()` to yield to queued coroutines. Blocking OS calls block
the scheduler's thread.

Waitable `go` handles, `spawn`, and calls that need separate thread-local closure
storage use native threads. A detached `go` on a different OS thread also uses
a native thread. Detached `go` calls also use native threads in programs that enable
`recover()`, scoped arenas, or `-prealloc`. Panic frames and allocation scopes belong
to the OS thread. `coroutines.sleep()` uses `time.sleep()` outside the scheduler.

This mode uses `-gc none`. Set up a compatible Photon C wrapper before running
the program. Download the one for your host from
[vlang/photonbin](https://github.com/vlang/photonbin) and save it as
`thirdparty/photon/photonwrapper.so` under the V checkout. Alternatively, set
`V_PHOTON_LIBRARY` to its absolute path at runtime. The wrapper's own shared
library dependencies must be installed.

```sh
./v -use-coroutines run examples/coroutines/simple_coroutines.v
```
