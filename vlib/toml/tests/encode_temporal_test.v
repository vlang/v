import time
import toml

struct TemporalRecord {
	title    string
	created  toml.DateTime
	day      toml.Date
	clock    toml.Time
	optional ?toml.Date
}

fn test_omit_empty_temporal_fields() {
	text := toml.encode(TemporalRecord{ title: 'hi', optional: toml.Date{} })
	assert text == 'title = "hi"'
	assert toml.decode[TemporalRecord](text)!.title == 'hi'
	full := TemporalRecord{
		created: toml.DateTime{'1970-01-01T00:00:00Z'}
		day:     toml.Date{'1970-01-01'}
		clock:   toml.Time{'00:00:00'}
	}
	assert toml.decode[TemporalRecord](toml.encode(full))! == full
}

struct TimeRecord {
	stamp   time.Time
	history []time.Time
}

fn test_encode_native_time_as_datetime() {
	text := toml.encode(TimeRecord{
		stamp:   time.unix(0)
		history: [time.unix_nanosecond(0, 123456789)]
	})
	assert text.starts_with('stamp = 1970-01-01T00:00:00Z\n')
	doc := toml.parse_text(text)!
	assert doc.value('stamp').datetime().datetime == '1970-01-01T00:00:00Z'
	assert doc.value('history[0]').datetime().datetime == '1970-01-01T00:00:00.123456789Z'
}

struct TemporalCollections {
	days    []toml.Date
	stamps  []toml.DateTime
	weeks   [][]toml.Date
	by_name map[string]toml.Time
}

fn test_omit_empty_temporal_values_in_collections() {
	first := toml.Date{'2000-01-01'}
	last := toml.Date{'2000-01-03'}
	noon := toml.Time{'12:00:00'}
	text := toml.encode(TemporalCollections{
		days:    [first, toml.Date{}, last]
		stamps:  [toml.DateTime{}]
		weeks:   [[toml.Date{}, last], [toml.Date{}]]
		by_name: {
			'noon':  noon
			'empty': toml.Time{}
		}
	})
	assert toml.decode[TemporalCollections](text)! == TemporalCollections{
		days:    [first, last]
		stamps:  []
		weeks:   [[last], []]
		by_name: {
			'noon': noon
		}
	}
	doc := toml.parse_text(text)!
	assert doc.value('days[1]').date() == last
	assert doc.value('days[2]') == toml.null
	assert doc.value('by_name.empty') == toml.null
}

struct NativeTimes {
	time.Time
	stamp    time.Time
	optional ?time.Time
	history  []time.Time
	weeks    [][]time.Time
	by_name  map[string]time.Time
}

fn test_decode_native_time() {
	a := time.unix(1700000000)
	b := time.unix_nanosecond(0, 123456789)
	times := NativeTimes{
		Time:     b
		stamp:    a
		optional: b
		history:  [a, b]
		weeks:    [[a], [b, a]]
		by_name:  {
			'a': a
			'b': b
		}
	}
	assert toml.decode[NativeTimes](toml.encode(times))! == times
}

struct TimeWithDefault {
	stamp   time.Time = time.unix(5)
	history []time.Time
}

fn test_decode_native_time_from_other_values() {
	offset := toml.decode[TimeWithDefault]('stamp = 2023-11-15T00:13:20+02:00')!
	assert offset.stamp.unix() == 1700000000
	space := toml.decode[TimeWithDefault]('stamp = 2023-11-14 22:13:20Z')!
	assert space.stamp.unix() == 1700000000
	// Only a date-time fits. A field keeps its default, and an element is skipped.
	other := toml.decode[TimeWithDefault]('stamp = "soon"\nhistory = ["x", 2023-11-14T22:13:20Z]')!
	assert other.stamp.unix() == 5
	assert other.history == [time.unix(1700000000)]
}
