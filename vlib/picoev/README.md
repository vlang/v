## Description

`picoev` is a V implementation of [picoev](https://github.com/kazuho/picoev),
which in turn is "A tiny, lightning fast event loop for network applications".

The HTTP callback receives a request once its headers and any body declared by
`Content-Length` are complete, even across multiple reads. The request must fit
in `Config.max_read` bytes including headers. A larger request reports
`RequestIsTooLongError` to the error callback. `Config.max_headers` limits the
number of headers, up to the parser capacity of 100.

`picoev.new` returns an error if the listen address cannot be resolved.
If socket setup, binding or listening fails, the newly opened socket is closed.

A timeout passed to `add` before `serve` starts counting when the descriptor is registered.

On kqueue platforms, `picoev_readwrite` registers both read and write notifications.
