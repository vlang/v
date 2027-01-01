module trace

import json2
import os
import sync

fn test_flight_recorder_bounded_capacity_and_order() {
	mut fr := new_flight_recorder(3)
	assert fr.len() == 0
	for i in 1 .. 7 {
		fr.push(Event{'e${i}', u64(i), u64(i * 10), 1})
	}
	assert fr.len() == 3
	snap := fr.snapshot()
	assert snap.len == 3
	assert snap.map(it.name) == ['e4', 'e5', 'e6']
	assert snap.map(it.start_us) == [u64(4), 5, 6]
	assert snap.map(it.dur_us) == [u64(40), 50, 60]
	// Several full laps must not corrupt the ring ordering.
	for i in 7 .. 13 {
		fr.push(Event{'e${i}', u64(i), u64(i * 10), 1})
	}
	snap2 := fr.snapshot()
	assert snap2.len == 3
	assert snap2.map(it.name) == ['e10', 'e11', 'e12']
	assert snap2.map(it.start_us) == [u64(10), 11, 12]
}

fn test_flight_recorder_partial_and_zero_capacity() {
	mut fr := new_flight_recorder(4)
	fr.push(Event{'first', 1, 5, 2})
	fr.push(Event{'second', 2, 6, 2})
	assert fr.len() == 2
	assert fr.snapshot().map(it.name) == ['first', 'second']
	assert fr.to_chrome_trace().contains('"name":"first"')

	for limit in [0, -1] {
		mut empty := new_flight_recorder(limit)
		empty.push(Event{'dropped', 1, 1, 1})
		assert empty.len() == 0
		assert empty.snapshot().len == 0
		assert empty.to_chrome_trace() == '{"traceEvents":[]}'
	}
}

fn test_flight_recorder_record_span() {
	mut t := new_tracer()
	mut fr := new_flight_recorder(8)
	mut s := t.span('flight')
	mut x := 0
	for _ in 0 .. 100000 {
		x += 1
	}
	_ = x
	fr.record_span(s)
	assert fr.len() == 1
	snap := fr.snapshot()
	assert snap[0].name == 'flight'
	assert snap[0].tid == s.tid
	assert snap[0].start_us == s.start / 1000
	assert snap[0].dur_us > 0, 'busy span must take measurable time'
	assert t.event_count() == 0, 'record_span must not end the span'
	s.end()
	assert t.event_count() == 1
	assert fr.len() == 1
}

fn test_flight_recorder_write_to() {
	mut fr := new_flight_recorder(3)
	fr.push(Event{'old "dropped"', 1, 10, 7})
	fr.push(Event{'req "quoted"', 2, 20, 7})
	fr.push(Event{'third', 3, 30, 8})
	fr.push(Event{'fourth', 4, 40, 9})
	assert fr.len() == 3

	path := os.join_path(os.temp_dir(), 'v-flight-recorder-test.json')
	defer {
		os.rm(path) or {}
	}
	fr.write_to(path)!
	contents := os.read_file(path)!
	assert contents.starts_with('{"traceEvents":[')
	assert contents.contains('"name":"req \\"quoted\\""')
	assert !contents.contains('dropped')

	decoded := json2.parse(contents)!
	events := decoded.as_map()['traceEvents']!.as_array()
	assert events.len == 3
	assert events[0].as_map()['name']!.str() == 'req "quoted"'
	assert events[0].as_map()['ts']!.u64() == 2
	assert events[0].as_map()['dur']!.u64() == 20
	assert events[1].as_map()['name']!.str() == 'third'
	assert events[2].as_map()['name']!.str() == 'fourth'
	assert events[2].as_map()['tid']!.u64() == 9
	assert events[2].as_map()['ph']!.str() == 'X'
	assert events[2].as_map()['pid']!.u64() > 0
}

fn test_flight_recorder_reset() {
	mut fr := new_flight_recorder(3)
	fr.push(Event{'a', 1, 1, 1})
	fr.push(Event{'b', 2, 1, 1})
	assert fr.len() == 2
	fr.reset()
	assert fr.len() == 0
	assert fr.snapshot().len == 0
	assert fr.to_chrome_trace() == '{"traceEvents":[]}'
	fr.push(Event{'c', 3, 1, 1})
	assert fr.len() == 1
	assert fr.snapshot().map(it.name) == ['c']
}

fn test_flight_recorder_concurrent_push() {
	mut fr := new_flight_recorder(64)
	done_ch := chan bool{cap: 8}
	defer {
		done_ch.close()
	}
	for _ in 0 .. 8 {
		spawn fn [mut fr, done_ch] () {
			for i in 0 .. 25 {
				fr.push(Event{'job', u64(i), 1, sync.thread_id()})
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 8 {
		_ := <-done_ch
	}
	assert fr.len() == 64
	snap := fr.snapshot()
	assert snap.len == 64
	assert snap.map(it.name).all(it == 'job')
	decoded := json2.parse(fr.to_chrome_trace())!
	assert decoded.as_map()['traceEvents']!.as_array().len == 64
}
