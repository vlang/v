module utf8

import encoding.utf8.validate as impl

// validate_str reports if str consists of valid UTF-8 runes
pub fn validate_str(str string) bool {
	return impl.utf8_string(str)
}

// validate reports if data consists of valid UTF-8 runes
pub fn validate(data &u8, len int) bool {
	return impl.utf8_data(data, len)
}

// validate_bytes reports if data consists of valid UTF-8 runes.
// Unlike validate, it takes a slice so callers cannot pass an out-of-bounds length.
pub fn validate_bytes(data []u8) bool {
	return validate(&u8(data.data), data.len)
}
