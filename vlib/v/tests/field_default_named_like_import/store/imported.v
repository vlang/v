module store

import first.part

// Imported has defaults that read a module. The main module imports another one with that name.
pub struct Imported {
pub:
	size int       = part.size
	kind part.Kind = part.Kind.large
	name string    = part.name()
}
