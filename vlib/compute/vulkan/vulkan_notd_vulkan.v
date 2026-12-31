module vulkan

import compute

// new_device returns an error: the Vulkan backend is only compiled with the
// vulkan define.
pub fn new_device() !compute.Device {
	return error('compute.vulkan: build with -d vulkan to enable the Vulkan backend')
}
