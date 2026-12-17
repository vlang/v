# V Allocation Profiler

Run the graphical allocation profiler from the repository root on a machine with graphics support.
By default it reads allocation snapshots written by `v.profiler`.

```sh
./v -enable-globals run cmd/tools/guiprof
```

Pass `--demo` to view simulated allocation data.

```sh
./v -enable-globals run cmd/tools/guiprof --demo
```
