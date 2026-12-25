# Discarded expressions in translated C

Files marked `@[translated]` allow expression statements whose values are unused, including
arithmetic expressions emitted by C2V.

A function, method, or `@[must_use]` struct/union type still warns when its result is
ignored. Use the result or explicitly discard it with `_ = call()` to acknowledge the
annotation.
