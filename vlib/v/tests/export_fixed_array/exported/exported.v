module exported

// matches checks each element at its original V width.
@[export: 'exported_matches']
pub fn matches(values [3]int, first int) bool {
	return values[0] == first && values[1] == -2 && values[2] == 3
}
