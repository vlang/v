# vbrowser

`v browser` serves browser output with the headers needed by SharedArrayBuffer and
WebContainers.

```sh
v browser serve <dir> [--host <host>] [--port <port>]
```

Defaults: `127.0.0.1:3000`. Port `0` asks the operating system for a free port.

Every response carries:

```text
Cross-Origin-Opener-Policy: same-origin
Cross-Origin-Embedder-Policy: require-corp
```

The server serves `index.html` for directory requests, redirects them to the path with a slash
at the end, sets common web MIME types, supports `GET` and `HEAD`, and rejects path traversal
outside the served root.
