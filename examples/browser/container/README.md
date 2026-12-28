# browser container example

Builds a WASI guest with V and runs it in a browser worker.

```sh
v run build.vsh
v browser serve dist
```

The first guest imports `browser.host_seed` from the worker and prints its value. The
second opens `/data.txt` with WASI `path_open` + `fd_read` and prints it. The page shows
both stdouts, exit codes, and a controlled stop. Files may be passed as text or as
`{"base64": "..."}` entries, the same form `rootfs_files_json` produces for an extracted
OCI rootfs.

For a real OCI image, convert it to a WASI module with
[container2wasm](https://github.com/container2wasm/container2wasm) first, then point
`container_worker.js` at that module. The included runner is a WASI sandbox, not a full
Linux kernel.
