module csv

import strconv

// decode maps CSV columns to string, boolean, integer and floating-point fields by name.
// For compatibility, malformed input returns the rows before the error. Use decode_checked to detect errors.
pub fn decode[T](data string) []T {
	mut result := []T{}
	decode_rows[T](data, mut result) or { return result }
	return result
}

// decode_checked maps CSV rows like decode and propagates CSV syntax errors.
// Numeric conversions use the same permissive rules as decode.
pub fn decode_checked[T](data string) ![]T {
	mut result := []T{}
	decode_rows[T](data, mut result)!
	return result
}

fn decode_rows[T](data string, mut result []T) ! {
	mut parser := new_reader(data)
	mut columns_names := []string{}
	mut i := 0
	for {
		items := parser.read() or {
			if err is EndOfFileError {
				return
			}
			return err
		}
		if i == 0 {
			for val in items {
				columns_names << val
			}
		} else {
			mut t_val := T{}
			$for field in T.fields {
				col := get_column(field.name, columns_names)
				if col > -1 && col < items.len {
					$if field.typ is string {
						t_val.$(field.name) = items[col]
					} $else $if field.typ is int {
						t_val.$(field.name) = items[col].int()
					} $else $if field.typ is i8 {
						t_val.$(field.name) = items[col].i8()
					} $else $if field.typ is i16 {
						t_val.$(field.name) = items[col].i16()
					} $else $if field.typ is i32 {
						t_val.$(field.name) = items[col].i32()
					} $else $if field.typ is i64 {
						t_val.$(field.name) = items[col].i64()
					} $else $if field.typ is u8 {
						t_val.$(field.name) = items[col].u8()
					} $else $if field.typ is u16 {
						t_val.$(field.name) = items[col].u16()
					} $else $if field.typ is u32 {
						t_val.$(field.name) = items[col].u32()
					} $else $if field.typ is u64 {
						t_val.$(field.name) = items[col].u64()
					} $else $if field.typ is f32 {
						t_val.$(field.name) = f32(strconv.atof64(items[col], allow_overflow: true) or {
							f32(0.0)
						})
					} $else $if field.typ is f64 {
						t_val.$(field.name) = strconv.atof64(items[col], allow_overflow: true) or {
							f64(0.0)
						}
					} $else $if field.typ is bool {
						t_val.$(field.name) = string_to_bool(items[col])
					}
				}
			}
			result << t_val
		}
		i++
	}
}

fn string_to_bool(val string) bool {
	l_val := val.to_lower().trim_space()
	if l_val == 'true' {
		return true
	}

	i_val := val.int()
	if i_val != 0 {
		return true
	}

	return false
}

fn get_column(name string, columns []string) int {
	for i, val in columns {
		if val == name {
			return i
		}
	}
	return -1
}
