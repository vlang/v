module builtin

// The Metal compiler loads this file with vlib/builtin/rune_map.v. Each row
// contains an inclusive range and the upper and lower case offsets.
fn vgpu_rune_case(value rune, lower bool) rune {
	c := int(value)
	if c < 128 {
		if lower && c >= 65 && c <= 90 {
			return rune(c + 32)
		}
		if !lower && c >= 97 && c <= 122 {
			return rune(c - 32)
		}
		return value
	}
	mut left := 0
	mut right := rune_maps.len / rune_maps_columns_in_row
	for left < right {
		mid := (left + right) / 2
		row := mid * rune_maps_columns_in_row
		first := int(rune_maps[row])
		if c < first {
			right = mid
		} else if c > int(rune_maps[row + 1]) {
			left = mid + 1
		} else {
			column := if lower { 3 } else { 2 }
			offset := int(rune_maps[row + column])
			if offset == rune_maps_ul || offset == rune_maps_utl {
				// Alternating upper/lower pairs or upper/title/lower triples.
				width := if offset == rune_maps_ul { 2 } else { 3 }
				upper := c - (c - first) % width
				if lower {
					return rune(upper + width - 1)
				}
				return rune(upper)
			}
			return rune(c + offset)
		}
	}
	return value
}

fn vgpu_string_case(s string, lower bool) string {
	mut chars := s.runes()
	for i, ch in chars {
		chars[i] = vgpu_rune_case(ch, lower)
	}
	return chars.string()
}
