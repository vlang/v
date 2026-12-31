module holder

import perms { AccessGrant }

// no_grant_text calls a method of a selectively imported alias outside of `main`.
pub fn no_grant_text() string {
	return AccessGrant.zero().grant_text()
}
