module fs

// clean_path normalizes a virtual path: forward slashes, no empty segments,
// no `.` segments, and `..` resolves against the preceding segment.
pub fn clean_path(path string) string {
	mut parts := []string{}
	for part in path.replace('\\', '/').split('/') {
		match part {
			'', '.' {
				continue
			}
			'..' {
				if parts.len > 0 {
					parts.pop()
				}
			}
			else {
				parts << part
			}
		}
	}
	return parts.join('/')
}
