import json2
import time

// `time.Time` is a struct, and this module's `Time` an enum of the same short name.
enum Time {
	morning
	evening
}

struct Slot {
	at Time
}

fn test_decode_an_enum_named_like_another_modules_struct() {
	assert time.Time{}.unix() == time.Time{}.unix()
	slot := json2.decode[Slot]('{"at":"evening"}')!
	assert slot.at == .evening
	assert json2.encode(slot) == '{"at":"evening"}'
}
