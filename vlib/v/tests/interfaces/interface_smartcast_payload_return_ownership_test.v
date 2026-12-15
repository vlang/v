// vtest vflags: -d ownership -gc none

struct PayloadError {
	value int
}

fn (e PayloadError) msg() string { return 'payload' }

fn (e PayloadError) code() int { return e.value }

fn matched(item IError) ?PayloadError {
	return match item {
		PayloadError {
			item
		}
		else {
			PayloadError{ value: 2 }
		}
	}
}

fn matched_result(item IError) !PayloadError {
	return match item {
		PayloadError {
			item
		}
		else {
			PayloadError{ value: 2 }
		}
	}
}

fn test_smartcast_ierror_payload_returned_as_option() {
	value := IError(PayloadError{ value: 1 })
	assert matched(value)?.value == 1
}

fn test_smartcast_ierror_payload_returned_as_result() {
	value := IError(PayloadError{ value: 1 })
	assert matched_result(value)!.value == 1
}
