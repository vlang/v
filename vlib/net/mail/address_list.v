module mail

// parse_address_list parses a comma-separated list of addresses. Commas
// inside quoted strings and comments do not split; empty entries are skipped.
pub fn parse_address_list(s string) ![]Address {
	mut out := []Address{}
	for part in split_address_list(s) {
		out << parse_address(part)!
	}
	return out
}
