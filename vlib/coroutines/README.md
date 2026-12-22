# Coroutines

`-use-coroutines` enables V's experimental native coroutine scheduler for the C backend
on macOS, Linux and Windows. A detached `go work()` queues work on the main OS thread. Call
`coroutines.sleep()` to run queued work from the main function or suspend a coroutine.
A zero duration gives the current ready tasks one turn. Plain `net` and `net.unix`
socket waits yield to the scheduler instead of blocking its thread. On Linux, `net`
waits park the coroutine on the goroutine runtime's epoll poller; other platforms
poll in 1 ms coroutine slices. Other blocking
calls still block the scheduler thread: file I/O, DNS, TLS handshakes and reads in
the `net.openssl` and `net.mbedtls` BIOs, and third-party blocking C calls. Use
`spawn` for those.
An active `closure.Lifetime.frame()` tracks callbacks created on its own coroutine
stack while other coroutines run.

Waitable `go` handles, `spawn`, and calls that need separate thread-local closure storage
use native threads. Detached `go` calls from other OS threads or in programs with
`recover()`, scoped arenas, or `-prealloc` also use native threads. `coroutines.sleep()`
uses `time.sleep()` on other OS threads.

This mode uses `-gc none`. Production Clang builds on Apple Silicon use a native
register switch. Other supported toolchains use the system context routines.

```sh
./v -use-coroutines run examples/coroutines/simple_coroutines.v
```
