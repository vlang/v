## Description

`log` provides your application logging services.
You can log to file or to the console and use different
logging levels, so that you are not overwhelmed by the logs.

## Basic usage

The log module creates a default Log instance by default, and
provides utility functions, that you can use to access it.
Note: the default Log instance is thread safe.

That makes it very convenient to use in subsystems, without having
to thread a log instance everywhere:

```v
import log

fn abc() {
	log.info('some information')
	log.warn('a warning')
}

// this will not be visible, the default log level is .info:
log.debug('a debug message')

log.set_level(.debug)

// this will be now visible, the log level was changed to .debug:
log.debug('a debug message')

abc()
```

## Advanced usage

You can also create your own log instances, with different options
applied to them:

```v
import log

fn main() {
	mut l := log.Log{}
	l.set_level(.info)
	l.set_full_logpath('./info.log')
	l.log_to_console_too()

	l.info('info')
	l.warn('warn')
	l.error('error')
	l.fatal('fatal') // panic, marked as [noreturn]
}
```

## Backwards compatibility

After 2025/01/21, the `log` module outputs to `stderr` by default.
Before that, it used `stdout` by default.

If you want to restore the previous behaviour, you have to explicitly call `log.use_stdout()` :

The replacement logger respects `-d log_default_level`, which defaults to `info`.

```v
import os
import log

fn main() {
	// log.info('this will be printed to stderr after 2025/01/21 by default')
	log.use_stdout()
	log.info('this will be printed to stdout')
}
```

If you want to just silence the note about the stdout -> stderr, during the transition period,
call `l.set_output_stream(os.stderr())` explicitly.

## Structured records

`Log` and `ThreadSafeLog` support `debug_with`, `info_with`, `warn_with`, `error_with`,
and `fatal_with`, each taking a message and a `map[string]string` of fields.
These methods emit one JSON object per line and respect the configured log level and targets.
The built-in `time`, `level`, and `msg` keys precede user fields sorted by key.
Fields with those reserved names are ignored, and all string keys and values are JSON escaped.
The plain logging methods retain their text format. `fatal_with` panics like `fatal`.
Use `ThreadSafeLog` when multiple threads share a logger.
File changes and writes use the same mutex. After setting a file path, you can call
`log_to_console_too()` repeatedly. Changing files keeps the console output enabled.

## Structured logging with log.slog

The `log.slog` submodule provides `RecordLogger`, a richer slog-style API with
typed attributes, pluggable handlers, derived loggers and context aware logging.
It lives in a separate module, so programs that only `import log` do not link it
(or its `context` and `rand` dependencies). Its text handler keeps the exact text
format of the plain `log` methods, and its `Level` type is `log.Level`.

```v
import log.slog
import os

fn main() {
	// A handler decides both the format and the destination.
	h := slog.new_text_handler(os.stderr(), slog.HandlerOptions{})

	// Derived loggers share the handler, so they stay thread safe.
	req_log := slog.new_logger(h).with(slog.str_attr('service', 'api'))

	req_log.info('request started', slog.int_attr('port', 8080))
	req_log.warn('slow response', slog.float_attr('seconds', 1.5))

	// a JSON handler writes newline delimited JSON with stable field order.
	jh := slog.new_json_handler(os.stderr(), slog.HandlerOptions{})
	slog.new_logger(jh).info('done', slog.bool_attr('ok', true))
}
```

As in Go's `log/slog`, `with_group` only qualifies attributes added after it:
`l.with(slog.str_attr('req', 'r1')).with_group('sub').info('m', slog.int_attr('n', 1))`
writes `"req":"r1","sub":{"n":1}`. Groups without attributes are omitted.
Derived loggers retain their inherited attributes across calls, including under `-autofree`.

The global `RecordLogger` returned by `slog.get_record_logger` writes JSON lines
on stderr. It is created on first use and follows the level of the default `log`
logger (`log.set_level`) until `slog.set_record_level` gives it its own level;
replace it with `slog.set_record_logger`. The package-level `log.info`,
`log.warn`, ... functions keep their plain `fn (string)` signatures.

```v
import log.slog

fn main() {
	slog.get_record_logger().info('user signed in', slog.str_attr('user', 'alice'))
}
```

Available attribute constructors: `str_attr`, `int_attr`, `float_attr`,
`bool_attr`, `time_attr`, `group` and `err`. User fields named `time`, `level`
or `msg` are ignored so a record cannot spoof its metadata. Non-finite floats
(NaN, infinity) are written as JSON `null`. For hot paths there are two
slice-free options: reuse an `Attrs` builder with `log_attrs` (it starts with
room for eight fields and grows if needed), or pass a stack allocated
`FixedAttrs` list (`fixed1` .. `fixed4`) to `log_fixed`. Built-in handlers
render into a reused scratch buffer and write it with a single call.

Built-in handlers: `TextHandler`, `JSONHandler`, `MultiHandler` and
`DiscardHandler`. `HandlerOptions` supports a fixed or runtime adjustable level,
`replace_attr` for redaction, time format, local time and source capture (when
compiled with call site support).

### Wrapping handlers

`SampledHandler` forwards one record in every N (deterministic) or with
probability 1/N (random). `AsyncHandler` moves formatting and I/O to a worker
thread. Each queued record carries the context it was logged with, and
handlers derived with `with`/`with_group` share the worker and queue of the
handler they were derived from: closing any of them flushes every queued
record and stops the shared worker. Because it buffers records, it is lossy
on abrupt exit: call `close()` to drain the queue before shutting down.

```v
import log.slog
import os

fn main() {
	h := slog.new_json_handler(os.stderr(), slog.HandlerOptions{})
	async_h := slog.new_async_handler(slog.new_sampled_handler(h, 10), 1024)
	defer { async_h.close() }
	slog.new_logger(async_h).info('sampled and asynchronous')
}
```
