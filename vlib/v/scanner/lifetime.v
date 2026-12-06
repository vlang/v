module scanner

// lifetime_end_at returns the byte offset after a lifetime token starting at offset.
pub fn lifetime_end_at(source string, offset int) ?int {
	if offset < 0 || offset >= source.len || source[offset] != `'` {
		return none
	}
	// This probe classifies source text without build preferences.
	probe := Scanner{
		pref:   unsafe { nil }
		src:    source
		offset: offset
	}
	return probe.lifetime_name_end()
}
