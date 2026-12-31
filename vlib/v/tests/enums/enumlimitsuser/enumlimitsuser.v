module enumlimitsuser

// The test that uses this module knows another module as `enumlimits`.
import v.tests.enums.enumlimits.other as enumlimits

pub enum Level {
	a = enumlimits.size
	b
}
