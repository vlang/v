module other

import a.store as items

// read uses `items` as a value. It is the constant of this module, which another
// file declares, although this file has an import with that name.
pub fn read() string {
	return '${items} ${items[1]} ${items.clear('text')}'
}
