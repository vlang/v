## Description

`picoev` is a V implementation of [picoev](https://github.com/kazuho/picoev),
which in turn is "A tiny, lightning fast event loop for network applications".

`picoev.new` returns an error if the listen address cannot be resolved.
If socket setup, binding or listening fails, the newly opened socket is closed.

A timeout passed to `add` before `serve` starts counting when the descriptor is registered.

On kqueue platforms, `picoev_readwrite` registers both read and write notifications.
