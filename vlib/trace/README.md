## Description

`trace` records manual spans using the monotonic clock. Create a tracer with `new_tracer()`,
open a span with `tracer.span(name)`, and call `span.end()` when the operation finishes.
The same span instance ignores repeated `end()` calls; copies have independent completion state
and should not both be ended. A span records the thread where it started, even if ended elsewhere.

`report()` returns per-name counts and total, average, and maximum durations in nanoseconds,
sorted by total duration. `to_chrome_trace()` exports completed spans as Chrome trace-event JSON
for Perfetto or Chrome tracing, with microsecond timestamps and durations.
`event_count()` counts completed spans. `reset()` clears recorded events and aggregates; spans
that remain open can still record when ended.

The tracer synchronizes its shared aggregates and event log. A span instance itself must be
ended by one caller at a time. The log retains every completed event until reset and does not
perform sampling or allocation tracking.

## Flight recorder

`FlightRecorder` adapts Go 1.25's `runtime/trace.FlightRecorder`
(https://pkg.go.dev/runtime/trace#FlightRecorder) to this module's event model.
`new_flight_recorder(max_events)` creates a bounded in-memory ring buffer that continuously keeps
the most recent events, the analogue of Go's byte budget for the last few seconds. Once full,
oldest events are overwritten; negative capacities are clamped to zero.

`push(event)` appends one `Event` (name, start_us, dur_us, tid). `record_span(span)` records the
elapsed time of an open span without ending it or modifying its tracer. `snapshot()` returns the
retained events in chronological order as a copy, `len()` returns how many are retained, and
`reset()` clears the buffer. `to_chrome_trace()` renders the same Chrome trace-event JSON as
`Tracer.to_chrome_trace()`, and `write_to(path)` writes that JSON to a file for inspection.
Shared state is protected by a mutex, so pushes and snapshots from multiple threads are safe;
a `Span` instance still has to be ended by one caller at a time.
