module aliases

import base { Thing }

pub struct Instance[T] {
	v T
}

pub fn Instance.parse(text string) string {
	return 'instance ${text}'
}

// An alias of an instance of a generic type does not have its static methods.
pub type OfInstance = Instance[int]
pub type OfSelected = Thing
pub type OfQualified = base.Thing
pub type OfAlias = OfSelected
