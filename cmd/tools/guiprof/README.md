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

Allocation filters apply to the list, keyboard navigation and frame selection.
Clicking a frame selects its first matching allocation. If no allocation matches,
the details pane clears. Frame labels use the numbers recorded in the snapshot.

In live mode, selections follow records as the snapshot advances. A selection clears
when its record leaves the snapshot or an allocation no longer matches the filter.
