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
