@[has_globals]
module ma

// Only the declaration of this global names its anonymous member type.
__global global_capture = C.ma_device_config{}.capture

// global_capture_channels sets and returns the channels of a global anonymous member.
pub fn global_capture_channels(channels int) int {
	global_capture.channels = channels
	return global_capture.channels
}
