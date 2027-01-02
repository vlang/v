module main

import colors { Shade }

// The import is used, if only in an anonymous struct.
struct Holder {
	inner struct {
		shade Shade
	}
}
