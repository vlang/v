module trace

import os
import sync
import time

// FlightRecorder keeps a bounded, continuously overwritten window of recent
// trace events, modelled on Go 1.25's runtime/trace.FlightRecorder. It answers
// "what happened in the last few seconds before this failure?" without letting
// the event log grow without bound. The window length is expressed as a maximum
// number of events, the analogue of Go's maximum recording size in bytes.
@[heap]
pub struct FlightRecorder {
mut:
	mutex    &sync.Mutex
	events   []Event
	capacity int
	head     int // next slot to write; oldest once the buffer is full
	count    int // number of valid events, at most capacity
}

// new_flight_recorder creates a FlightRecorder retaining at most max_events
// events. Negative capacities are clamped to zero (no events are retained).
pub fn new_flight_recorder(max_events int) &FlightRecorder {
	capacity := if max_events < 0 { 0 } else { max_events }
	return &FlightRecorder{
		mutex:    sync.new_mutex()
		events:   []Event{len: capacity}
		capacity: capacity
	}
}

// record_span records the elapsed time since span started without ending the
// span or modifying its tracer. Zero-capacity recorders drop the event.
pub fn (mut fr FlightRecorder) record_span(span Span) {
	dur_ns := time.sys_mono_now() - span.start
	fr.push(Event{
		name:     span.name
		start_us: span.start / 1000
		dur_us:   dur_ns / 1000
		tid:      span.tid
	})
}

// push appends one event, overwriting the oldest event when the buffer is full.
pub fn (mut fr FlightRecorder) push(event Event) {
	fr.mutex.lock()
	defer {
		fr.mutex.unlock()
	}
	if fr.capacity == 0 {
		return
	}
	fr.events[fr.head] = event
	fr.head = (fr.head + 1) % fr.capacity
	if fr.count < fr.capacity {
		fr.count++
	}
}

// snapshot returns the retained events in chronological order (oldest first).
// The result is a copy and is unaffected by later pushes or resets.
pub fn (fr &FlightRecorder) snapshot() []Event {
	fr.mutex.lock()
	defer {
		fr.mutex.unlock()
	}
	mut out := []Event{cap: fr.count}
	if fr.count == 0 {
		return out
	}
	oldest := if fr.count == fr.capacity { fr.head } else { 0 }
	for i in 0 .. fr.count {
		out << fr.events[(oldest + i) % fr.capacity]
	}
	return out
}

// to_chrome_trace renders the retained events in Chrome trace-event JSON.
pub fn (fr &FlightRecorder) to_chrome_trace() string {
	return events_to_chrome_trace(fr.snapshot())
}

// write_to writes the retained events as Chrome trace JSON to path.
pub fn (fr &FlightRecorder) write_to(path string) ! {
	os.write_file(path, fr.to_chrome_trace())!
}

// reset clears all retained events and releases their references.
pub fn (mut fr FlightRecorder) reset() {
	fr.mutex.lock()
	defer {
		fr.mutex.unlock()
	}
	fr.events = []Event{len: fr.capacity}
	fr.head = 0
	fr.count = 0
}

// len returns the number of events currently retained.
pub fn (fr &FlightRecorder) len() int {
	fr.mutex.lock()
	defer {
		fr.mutex.unlock()
	}
	return fr.count
}
