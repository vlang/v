module store

import settings

// read creates a Box in a file that imports a module with the name of a constant that another
// file of this module declares. The import counts for this file, not for the defaults.
pub fn read() string {
	b := Box{}
	return '${b.level} ${settings.level}'
}
