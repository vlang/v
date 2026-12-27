module semver

// * Private functions.
@[inline]
fn is_version_valid(input string) bool {
	raw_ver := parse(input)
	return raw_ver.is_valid()
}

@[inline]
fn coerce_version(input string) !Version {
	raw_ver := parse(input)
	return raw_ver.coerce() or { return error('Invalid version for input "${input}"') }
}

@[inline]
fn increment_version(ver Version, typ Increment) Version {
	mut major := ver.major
	mut minor := ver.minor
	mut patch := ver.patch
	match typ {
		.major {
			major++
			minor = 0
			patch = 0
		}
		.minor {
			minor++
			patch = 0
		}
		.patch {
			patch++
		}
	}

	// A new version drops the prerelease and build metadata of the old one.
	return Version{major, minor, patch, '', ''}
}

// has_no_empty_identifier reports whether every dot-separated identifier of a
// prerelease or build part is non-empty. A part whose `-` or `+` separator is
// present must hold at least one identifier.
fn has_no_empty_identifier(input string, present bool) bool {
	if !present {
		return true
	}
	return input.len > 0 && input[0] != `.` && input[input.len - 1] != `.` && !input.contains('..')
}

fn is_valid_string(input string) bool {
	for c in input {
		if !(c.is_letter() || c.is_digit() || c == `.` || c == `-`) {
			return false
		}
	}
	return true
}

// is_valid_number reports whether input is a run of decimal digits.
//
// An empty string is not a number. Returning true for it let `coerce_version(''`
// succeed as `0.0.0`, which turned an empty range into the exact pin `=0.0.0`
// instead of the `*` the grammar calls for.
fn is_valid_number(input string) bool {
	if input.len == 0 {
		return false
	}
	for c in input {
		if !c.is_digit() {
			return false
		}
	}
	return true
}

// has_leading_zero reports whether input is a numeric identifier with a
// leading zero, which SemVer 2.0.0 (items 2 and 9) forbids, e.g. `01`.
fn has_leading_zero(input string) bool {
	return input.len > 1 && input[0] == `0` && is_valid_number(input)
}

// fits_in_int reports whether the decimal digit string input fits in a V int,
// so parsing it does not silently saturate or wrap (e.g. `99999999999999999999`).
fn fits_in_int(input string) bool {
	trimmed := input.trim_left('0')
	if trimmed.len < 10 {
		return true
	}
	if trimmed.len > 10 {
		return false
	}
	return trimmed <= '2147483647'
}
