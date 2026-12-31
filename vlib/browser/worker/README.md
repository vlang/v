# browser.worker

Browser worker helpers for the V JavaScript backend.

- `worker_spawn(url, kind, name)` starts a worker. `kind` is `"module"` or `"classic"`;
  `worker_js_type` maps the enum.
- `worker_post`, `worker_on_message`, `worker_on_error`, and `worker_terminate` mirror the
  browser API.

Callbacks receive strings. Transferable objects are not wrapped yet: pass a `JS.Any` payload when
needed.
