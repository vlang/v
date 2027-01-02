module vulkan

import compute
import os

// The Vulkan core constants the backend needs. The C binding declares types
// and entry points only, so their values are repeated here from
// vulkan_core.h.
const vk_success = i32(0)
const vk_api_version_1_0 = u32(0x00400000)
const vk_queue_compute_bit = u32(0x2)
const vk_sharing_mode_exclusive = u32(0)
const vk_buffer_usage_transfer_src_bit = u32(0x1)
const vk_buffer_usage_transfer_dst_bit = u32(0x2)
const vk_buffer_usage_uniform_buffer_bit = u32(0x10)
const vk_buffer_usage_storage_buffer_bit = u32(0x20)
const vk_image_usage_transfer_src_bit = u32(0x1)
const vk_image_usage_transfer_dst_bit = u32(0x2)
const vk_image_usage_sampled_bit = u32(0x4)
const vk_image_usage_storage_bit = u32(0x8)
const vk_image_type_2d = u32(1)
const vk_image_tiling_optimal = u32(0)
const vk_image_view_type_2d = u32(1)
const vk_component_swizzle_identity = u32(0)
const vk_image_aspect_color_bit = u32(0x1)
const vk_format_r8g8b8a8_unorm = u32(37)
const vk_format_r32_uint = u32(98)
const vk_format_r32_sfloat = u32(100)
const vk_format_rgba32_sfloat = u32(109)
const vk_image_layout_undefined = u32(0)
const vk_image_layout_general = u32(1)
const vk_image_layout_shader_read_only_optimal = u32(5)
const vk_image_layout_transfer_src_optimal = u32(6)
const vk_image_layout_transfer_dst_optimal = u32(7)
const vk_memory_property_device_local_bit = u32(0x1)
const vk_memory_property_host_visible_bit = u32(0x2)
const vk_memory_property_host_coherent_bit = u32(0x4)
const vk_descriptor_type_sampler = u32(0)
const vk_descriptor_type_sampled_image = u32(2)
const vk_descriptor_type_storage_image = u32(3)
const vk_descriptor_type_uniform_buffer = u32(6)
const vk_descriptor_type_storage_buffer = u32(7)
const vk_filter_nearest = u32(0)
const vk_filter_linear = u32(1)
const vk_sampler_mipmap_mode_nearest = u32(0)
const vk_sampler_address_mode_repeat = u32(0)
const vk_sampler_address_mode_mirrored_repeat = u32(1)
const vk_sampler_address_mode_clamp_to_edge = u32(2)
const vk_shader_stage_compute_bit = u32(0x20)
const vk_pipeline_bind_point_compute = u32(1)
const vk_command_pool_create_reset_command_buffer_bit = u32(0x2)
const vk_command_buffer_level_primary = u32(0)
const vk_pipeline_stage_compute_shader = u32(0x800)
const vk_pipeline_stage_transfer = u32(0x1000)
const vk_pipeline_stage_host = u32(0x4000)
const vk_pipeline_stage_top_of_pipe = u32(0x1)
const vk_access_shader_read = u32(0x20)
const vk_access_shader_write = u32(0x40)
const vk_access_transfer_read = u32(0x800)
const vk_access_transfer_write = u32(0x1000)
const vk_access_host_read = u32(0x2000)
const vk_access_host_write = u32(0x4000)
const vk_queue_family_ignored = u32(0xFFFFFFFF)

// VkStructureType values, in the order vulkan_core.h declares them.
const vk_structure_type_application_info = u32(0)
const vk_structure_type_instance_create_info = u32(1)
const vk_structure_type_device_queue_create_info = u32(2)
const vk_structure_type_device_create_info = u32(3)
const vk_structure_type_submit_info = u32(4)
const vk_structure_type_memory_allocate_info = u32(5)
const vk_structure_type_fence_create_info = u32(8)
const vk_structure_type_buffer_create_info = u32(12)
const vk_structure_type_image_create_info = u32(14)
const vk_structure_type_image_view_create_info = u32(15)
const vk_structure_type_shader_module_create_info = u32(16)
const vk_structure_type_pipeline_shader_stage_create_info = u32(18)
const vk_structure_type_compute_pipeline_create_info = u32(29)
const vk_structure_type_pipeline_layout_create_info = u32(30)
const vk_structure_type_sampler_create_info = u32(31)
const vk_structure_type_descriptor_set_layout_create_info = u32(32)
const vk_structure_type_descriptor_pool_create_info = u32(33)
const vk_structure_type_descriptor_set_allocate_info = u32(34)
const vk_structure_type_write_descriptor_set = u32(35)
const vk_structure_type_command_pool_create_info = u32(39)
const vk_structure_type_command_buffer_allocate_info = u32(40)
const vk_structure_type_command_buffer_begin_info = u32(42)
const vk_structure_type_buffer_memory_barrier = u32(44)
const vk_structure_type_image_memory_barrier = u32(45)

// VulkanBackend implements compute.Backend with a Vulkan compute queue.
//
// Buffers are host-visible and persistently mapped, so upload and download are
// plain memory copies. The backend is meant to be portable and simple rather
// than the fastest possible path.
pub struct VulkanBackend {
mut:
	instance          voidptr
	physical_device   voidptr
	device            voidptr
	queue             voidptr
	queue_family      u32
	command_pool      u64
	memory_properties C.VkPhysicalDeviceMemoryProperties
	buffers           map[int]VulkanBuffer
	images            map[int]VulkanImage
	samplers          map[int]u64
	programs          map[int]VulkanProgram
	pipelines         map[int]VulkanPipeline
	events            map[int]VulkanEvent
	next_id           int
	next_event_id     int
}

// VulkanBuffer is a VkBuffer together with the memory bound to it and its
// persistent host mapping.
struct VulkanBuffer {
	handle u64
	memory u64
	mapped voidptr
	size   int
	usage  compute.BufferUsage
}

// VulkanImage is a VkImage with its memory, its view and the layout its
// contents are currently in.
struct VulkanImage {
	image  u64
	memory u64
	view   u64
	width  int
	height int
	format compute.TextureFormat
mut:
	layout u32
}

// VulkanProgram is one registered program metadata document.
struct VulkanProgram {
	metadata compute.ProgramMetadata
}

// VulkanResource maps one reflected entry-point resource to its descriptor.
struct VulkanResource {
	name            string
	group           u32
	binding         u32
	descriptor_type u32
}

// VulkanPipeline is one compute pipeline and the descriptor set layouts it
// owns, one per descriptor set index.
struct VulkanPipeline {
	handle      u64
	layout      u64
	set_layouts []u64
	resources   []VulkanResource
	group_count int
}

// VulkanEvent is one submitted command buffer and the fence that signals it.
struct VulkanEvent {
	fence           u64
	command_buffer  voidptr
	descriptor_pool u64
	buffers         []int
	textures        []int
	samplers        []int
}

// VulkanRecordedResources collects the resource ids a recorded command buffer
// references, so their events can keep them alive until they complete.
struct VulkanRecordedResources {
mut:
	buffers  []int
	textures []int
	samplers []int
}

// check_result turns a Vulkan VkResult into a V error naming the failed call.
fn check_result(result i32, call string) ! {
	if result != vk_success {
		return error('compute.vulkan: ${call} failed with VkResult ${result}')
	}
}

// new_backend creates a Vulkan instance, picks the first physical device with a
// compute queue family and prepares the device, queue, command pool and memory
// properties the backend needs.
pub fn new_backend() !&VulkanBackend {
	app_info := C.VkApplicationInfo{
		sType:      vk_structure_type_application_info
		apiVersion: vk_api_version_1_0
	}
	instance_info := C.VkInstanceCreateInfo{
		sType:            vk_structure_type_instance_create_info
		pApplicationInfo: &app_info
	}
	mut instance := voidptr(0)
	check_result(C.vkCreateInstance(&instance_info, unsafe { nil }, &instance),
		'vkCreateInstance')!
	mut instance_ready := false
	defer {
		if !instance_ready {
			C.vkDestroyInstance(instance, unsafe { nil })
		}
	}
	mut physical_device_count := u32(0)
	check_result(C.vkEnumeratePhysicalDevices(instance, &physical_device_count, unsafe { nil }),
		'vkEnumeratePhysicalDevices')!
	if physical_device_count == 0 {
		return error('compute.vulkan: no Vulkan physical devices found')
	}
	mut physical_devices := []voidptr{len: int(physical_device_count), init: unsafe { nil }}
	check_result(C.vkEnumeratePhysicalDevices(instance, &physical_device_count,
		physical_devices.data), 'vkEnumeratePhysicalDevices')!
	mut physical_device := voidptr(0)
	mut queue_family := u32(0)
	mut found := false
	for candidate in physical_devices {
		mut family_count := u32(0)
		C.vkGetPhysicalDeviceQueueFamilyProperties(candidate, &family_count, unsafe { nil })
		if family_count == 0 {
			continue
		}
		mut families := []C.VkQueueFamilyProperties{len: int(family_count)}
		C.vkGetPhysicalDeviceQueueFamilyProperties(candidate, &family_count, families.data)
		for index, family in families {
			if (family.queueFlags & vk_queue_compute_bit) != 0 {
				physical_device = candidate
				queue_family = u32(index)
				found = true
				break
			}
		}
		if found {
			break
		}
	}
	if !found {
		return error('compute.vulkan: no physical device with a compute queue family')
	}
	mut priority := f32(1.0)
	queue_info := C.VkDeviceQueueCreateInfo{
		sType:            vk_structure_type_device_queue_create_info
		queueFamilyIndex: queue_family
		queueCount:       1
		pQueuePriorities: &priority
	}
	device_info := C.VkDeviceCreateInfo{
		sType:                vk_structure_type_device_create_info
		queueCreateInfoCount: 1
		pQueueCreateInfos:    &queue_info
	}
	mut device := voidptr(0)
	check_result(C.vkCreateDevice(physical_device, &device_info, unsafe { nil }, &device),
		'vkCreateDevice')!
	mut device_ready := false
	defer {
		if !device_ready {
			C.vkDestroyDevice(device, unsafe { nil })
		}
	}
	mut queue := voidptr(0)
	C.vkGetDeviceQueue(device, queue_family, 0, &queue)
	pool_info := C.VkCommandPoolCreateInfo{
		sType:            vk_structure_type_command_pool_create_info
		flags:            vk_command_pool_create_reset_command_buffer_bit
		queueFamilyIndex: queue_family
	}
	mut command_pool := u64(0)
	check_result(C.vkCreateCommandPool(device, &pool_info, unsafe { nil }, &command_pool),
		'vkCreateCommandPool')!
	mut memory_properties := C.VkPhysicalDeviceMemoryProperties{}
	C.vkGetPhysicalDeviceMemoryProperties(physical_device, &memory_properties)
	instance_ready = true
	device_ready = true
	return &VulkanBackend{
		instance:          instance
		physical_device:   physical_device
		device:            device
		queue:             queue
		queue_family:      queue_family
		command_pool:      command_pool
		memory_properties: memory_properties
		buffers:           map[int]VulkanBuffer{}
		programs:          map[int]VulkanProgram{}
		pipelines:         map[int]VulkanPipeline{}
		events:            map[int]VulkanEvent{}
		next_id:           1
		next_event_id:     1
	}
}

// new_device wraps a new Vulkan backend in a compute.Device.
pub fn new_device() !compute.Device {
	return compute.new_device(new_backend()!)
}

// name returns the backend name.
pub fn (b &VulkanBackend) name() string {
	return 'vulkan'
}

// info describes the Vulkan compute device.
pub fn (b &VulkanBackend) info() compute.DeviceInfo {
	return compute.DeviceInfo{
		name:         'vulkan compute'
		backend:      'vulkan'
		capabilities: [compute.Capability.execute, compute.Capability.host_memory]
	}
}

// buffer_at returns the buffer registered under `id`.
fn (b &VulkanBackend) buffer_at(id int) !VulkanBuffer {
	return b.buffers[id] or { return error('compute.vulkan: unknown buffer id ${id}') }
}

// check_range validates an offset and size against a buffer capacity.
fn check_range(kind string, offset int, size int, capacity int) ! {
	if offset < 0 {
		return error('compute.vulkan: ${kind} offset ${offset} is negative')
	}
	if size < 0 {
		return error('compute.vulkan: ${kind} size ${size} is negative')
	}
	if offset + size > capacity {
		return error('compute.vulkan: ${kind} of ${size} bytes at offset ${offset} ' +
			'exceeds buffer size ${capacity}')
	}
}

// memory_type_index picks a memory type that supports `type_bits` and every
// flag in `required_flags`.
fn (b &VulkanBackend) memory_type_index(type_bits u32, required_flags u32) !u32 {
	for index in 0 .. int(b.memory_properties.memoryTypeCount) {
		if (type_bits & (u32(1) << index)) == 0 {
			continue
		}
		flags := b.memory_properties.memoryTypes[index].propertyFlags
		if (flags & required_flags) == required_flags {
			return u32(index)
		}
	}
	return error('compute.vulkan: no memory type with required flags ${required_flags}')
}

// read_buffer returns a copy of `size` bytes starting at `offset`. Buffers in
// host-visible memory are read directly; all others are copied through a
// staging buffer.
pub fn (b &VulkanBackend) read_buffer(id int, offset int, size int) ![]u8 {
	buffer := b.buffer_at(id)!
	check_range('read', offset, size, buffer.size)!
	mut data := []u8{len: size}
	if buffer.mapped != voidptr(0) {
		unsafe {
			vmemcpy(data.data, &u8(buffer.mapped) + offset, size)
		}
		return data
	}
	staging := b.create_staging_buffer(size)!
	defer {
		b.destroy_staging_buffer(staging)
	}
	b.copy_buffer(buffer.handle, staging.handle, u64(size), offset, 0, false)!
	unsafe {
		vmemcpy(data.data, staging.mapped, size)
	}
	return data
}

// create_buffer allocates a Vulkan buffer in device-local memory when the
// device has it, maps it only when that memory is host-visible and coherent,
// and returns its id.
pub fn (mut b VulkanBackend) create_buffer(size int, usage compute.BufferUsage) !int {
	if size <= 0 {
		return error('compute.vulkan: buffer size must be positive, got ${size}')
	}
	usage_flags := vk_buffer_usage_storage_buffer_bit | vk_buffer_usage_uniform_buffer_bit |
		vk_buffer_usage_transfer_src_bit | vk_buffer_usage_transfer_dst_bit
	create_info := C.VkBufferCreateInfo{
		sType:       vk_structure_type_buffer_create_info
		size:        u64(size)
		usage:       usage_flags
		sharingMode: vk_sharing_mode_exclusive
	}
	mut handle := u64(0)
	check_result(C.vkCreateBuffer(b.device, &create_info, unsafe { nil }, &handle),
		'vkCreateBuffer')!
	mut memory := u64(0)
	mut committed := false
	defer {
		if !committed {
			C.vkDestroyBuffer(b.device, handle, unsafe { nil })
			if memory != u64(0) {
				C.vkFreeMemory(b.device, memory, unsafe { nil })
			}
		}
	}
	mut requirements := C.VkMemoryRequirements{}
	C.vkGetBufferMemoryRequirements(b.device, handle, &requirements)
	required_flags := vk_memory_property_device_local_bit
	memory_type := b.memory_type_index(requirements.memoryTypeBits, required_flags)!
	memory_flags := b.memory_properties.memoryTypes[memory_type].propertyFlags
	allocate_info := C.VkMemoryAllocateInfo{
		sType:           vk_structure_type_memory_allocate_info
		allocationSize:  requirements.size
		memoryTypeIndex: memory_type
	}
	check_result(C.vkAllocateMemory(b.device, &allocate_info, unsafe { nil }, &memory),
		'vkAllocateMemory')!
	check_result(C.vkBindBufferMemory(b.device, handle, memory, 0), 'vkBindBufferMemory')!
	mut mapped := voidptr(0)
	host_visible := vk_memory_property_host_visible_bit | vk_memory_property_host_coherent_bit
	if (memory_flags & host_visible) == host_visible {
		check_result(C.vkMapMemory(b.device, memory, 0, requirements.size, 0, &mapped),
			'vkMapMemory')!
	}
	id := b.next_id
	b.next_id++
	b.buffers[id] = VulkanBuffer{
		handle: handle
		memory: memory
		mapped: mapped
		size:   size
		usage:  usage
	}
	committed = true
	return id
}

// destroy_buffer releases the buffer with `id`. It refuses while a submitted
// event still references the buffer.
pub fn (mut b VulkanBackend) destroy_buffer(id int) ! {
	buffer := b.buffer_at(id)!
	for _, event in b.events {
		if id in event.buffers {
			return error('compute.vulkan: buffer ${id} is still used by a pending event')
		}
	}
	if buffer.mapped != voidptr(0) {
		C.vkUnmapMemory(b.device, buffer.memory)
	}
	C.vkDestroyBuffer(b.device, buffer.handle, unsafe { nil })
	C.vkFreeMemory(b.device, buffer.memory, unsafe { nil })
	b.buffers.delete(id)
}

// write_buffer copies `data` into the buffer starting at `offset`. Buffers in
// host-visible memory are written directly; all others are copied through a
// staging buffer.
pub fn (mut b VulkanBackend) write_buffer(id int, offset int, data []u8) ! {
	buffer := b.buffer_at(id)!
	check_range('write', offset, data.len, buffer.size)!
	if buffer.mapped != voidptr(0) {
		unsafe {
			vmemcpy(&u8(buffer.mapped) + offset, data.data, data.len)
		}
		return
	}
	staging := b.create_staging_buffer(data.len)!
	defer {
		b.destroy_staging_buffer(staging)
	}
	unsafe {
		vmemcpy(staging.mapped, data.data, data.len)
	}
	b.copy_buffer(staging.handle, buffer.handle, u64(data.len), 0, offset, true)!
}

// create_staging_buffer allocates a mapped, host-visible buffer for transfers.
fn (b &VulkanBackend) create_staging_buffer(size int) !VulkanBuffer {
	create_info := C.VkBufferCreateInfo{
		sType:       vk_structure_type_buffer_create_info
		size:        u64(size)
		usage:       vk_buffer_usage_transfer_src_bit | vk_buffer_usage_transfer_dst_bit
		sharingMode: vk_sharing_mode_exclusive
	}
	mut handle := u64(0)
	check_result(C.vkCreateBuffer(b.device, &create_info, unsafe { nil }, &handle),
		'vkCreateBuffer')!
	mut memory := u64(0)
	mut mapped := voidptr(0)
	mut committed := false
	defer {
		if !committed {
			C.vkDestroyBuffer(b.device, handle, unsafe { nil })
			if memory != u64(0) {
				C.vkFreeMemory(b.device, memory, unsafe { nil })
			}
		}
	}
	mut requirements := C.VkMemoryRequirements{}
	C.vkGetBufferMemoryRequirements(b.device, handle, &requirements)
	required_flags := vk_memory_property_host_visible_bit |
		vk_memory_property_host_coherent_bit
	memory_type := b.memory_type_index(requirements.memoryTypeBits, required_flags)!
	allocate_info := C.VkMemoryAllocateInfo{
		sType:           vk_structure_type_memory_allocate_info
		allocationSize:  requirements.size
		memoryTypeIndex: memory_type
	}
	check_result(C.vkAllocateMemory(b.device, &allocate_info, unsafe { nil }, &memory),
		'vkAllocateMemory')!
	check_result(C.vkBindBufferMemory(b.device, handle, memory, 0), 'vkBindBufferMemory')!
	check_result(C.vkMapMemory(b.device, memory, 0, requirements.size, 0, &mapped),
		'vkMapMemory')!
	committed = true
	return VulkanBuffer{
		handle: handle
		memory: memory
		mapped: mapped
		size:   size
	}
}

// destroy_staging_buffer releases a staging buffer and its mapping.
fn (b &VulkanBackend) destroy_staging_buffer(staging VulkanBuffer) {
	C.vkUnmapMemory(b.device, staging.memory)
	C.vkDestroyBuffer(b.device, staging.handle, unsafe { nil })
	C.vkFreeMemory(b.device, staging.memory, unsafe { nil })
}

// buffer_barrier records a memory dependency for one buffer.
fn buffer_barrier(command_buffer voidptr, buffer u64, src_stage u32, dst_stage u32,
	src_access u32, dst_access u32) {
	barrier := C.VkBufferMemoryBarrier{
		sType:               vk_structure_type_buffer_memory_barrier
		srcAccessMask:       src_access
		dstAccessMask:       dst_access
		srcQueueFamilyIndex: vk_queue_family_ignored
		dstQueueFamilyIndex: vk_queue_family_ignored
		buffer:              buffer
		offset:              0
		size:                u64(0xFFFFFFFFFFFFFFFF)
	}
	C.vkCmdPipelineBarrier(command_buffer, src_stage, dst_stage, u32(0), u32(0),
		unsafe { nil }, u32(1), &barrier, u32(0), unsafe { nil })
}

// submit_immediate ends and submits one command buffer, then waits for it.
fn (b &VulkanBackend) submit_immediate(command_buffer voidptr) ! {
	check_result(C.vkEndCommandBuffer(command_buffer), 'vkEndCommandBuffer')!
	fence_info := C.VkFenceCreateInfo{
		sType: vk_structure_type_fence_create_info
	}
	mut fence := u64(0)
	check_result(C.vkCreateFence(b.device, &fence_info, unsafe { nil }, &fence),
		'vkCreateFence')!
	submit_info := C.VkSubmitInfo{
		sType:              vk_structure_type_submit_info
		commandBufferCount: 1
		pCommandBuffers:    &command_buffer
	}
	result := C.vkQueueSubmit(b.queue, 1, &submit_info, fence)
	if result != vk_success {
		C.vkDestroyFence(b.device, fence, unsafe { nil })
		check_result(result, 'vkQueueSubmit')!
	}
	check_result(C.vkWaitForFences(b.device, 1, &fence, 1, u64(0xFFFFFFFFFFFFFFFF)),
		'vkWaitForFences')!
	C.vkDestroyFence(b.device, fence, unsafe { nil })
}

// copy_buffer records and waits for one buffer-to-buffer copy, with barriers
// that make the transfer visible to the source and destination users.
fn (b &VulkanBackend) copy_buffer(src u64, dst u64, size u64, src_offset int, dst_offset int,
	to_device bool) ! {
	allocate_info := C.VkCommandBufferAllocateInfo{
		sType:              vk_structure_type_command_buffer_allocate_info
		commandPool:        b.command_pool
		level:              vk_command_buffer_level_primary
		commandBufferCount: 1
	}
	mut command_buffer := voidptr(0)
	check_result(C.vkAllocateCommandBuffers(b.device, &allocate_info, &command_buffer),
		'vkAllocateCommandBuffers')!
	mut submitted := false
	defer {
		if !submitted {
			C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
		}
	}
	begin_info := C.VkCommandBufferBeginInfo{
		sType: vk_structure_type_command_buffer_begin_info
	}
	check_result(C.vkBeginCommandBuffer(command_buffer, &begin_info),
		'vkBeginCommandBuffer')!
	if to_device {
		buffer_barrier(command_buffer, src, vk_pipeline_stage_host, vk_pipeline_stage_transfer,
			vk_access_host_write, vk_access_transfer_read)
		buffer_barrier(command_buffer, dst, vk_pipeline_stage_top_of_pipe,
			vk_pipeline_stage_transfer, u32(0), vk_access_transfer_write)
	} else {
		buffer_barrier(command_buffer, src, vk_pipeline_stage_compute_shader,
			vk_pipeline_stage_transfer, vk_access_shader_write, vk_access_transfer_read)
	}
	region := C.VkBufferCopy{
		srcOffset: u64(src_offset)
		dstOffset: u64(dst_offset)
		size:      size
	}
	C.vkCmdCopyBuffer(command_buffer, src, dst, 1, &region)
	if to_device {
		buffer_barrier(command_buffer, dst, vk_pipeline_stage_transfer,
			vk_pipeline_stage_compute_shader, vk_access_transfer_write,
			vk_access_shader_read | vk_access_shader_write)
	} else {
		buffer_barrier(command_buffer, dst, vk_pipeline_stage_transfer,
			vk_pipeline_stage_host, vk_access_transfer_write, vk_access_host_read)
	}
	b.submit_immediate(command_buffer)!
	submitted = true
	C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
}

// image_at returns the texture registered under `id`.
fn (b &VulkanBackend) image_at(id int) !VulkanImage {
	return b.images[id] or { return error('compute.vulkan: unknown texture id ${id}') }
}

// sampler_at returns the VkSampler registered under `id`.
fn (b &VulkanBackend) sampler_at(id int) !u64 {
	return b.samplers[id] or { return error('compute.vulkan: unknown sampler id ${id}') }
}

// start_immediate allocates and begins a one-shot command buffer for a
// transfer that is submitted and waited for right away.
fn (b &VulkanBackend) start_immediate() !voidptr {
	allocate_info := C.VkCommandBufferAllocateInfo{
		sType:              vk_structure_type_command_buffer_allocate_info
		commandPool:        b.command_pool
		level:              vk_command_buffer_level_primary
		commandBufferCount: 1
	}
	mut command_buffer := voidptr(0)
	check_result(C.vkAllocateCommandBuffers(b.device, &allocate_info, &command_buffer),
		'vkAllocateCommandBuffers')!
	begin_info := C.VkCommandBufferBeginInfo{
		sType: vk_structure_type_command_buffer_begin_info
	}
	result := C.vkBeginCommandBuffer(command_buffer, &begin_info)
	if result != vk_success {
		C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
		check_result(result, 'vkBeginCommandBuffer')!
	}
	return command_buffer
}

// image_barrier records a layout transition and memory dependency for one
// image.
fn image_barrier(command_buffer voidptr, image u64, old_layout u32, new_layout u32,
	src_stage u32, dst_stage u32, src_access u32, dst_access u32) {
	barrier := C.VkImageMemoryBarrier{
		sType:               vk_structure_type_image_memory_barrier
		srcAccessMask:       src_access
		dstAccessMask:       dst_access
		oldLayout:           old_layout
		newLayout:           new_layout
		srcQueueFamilyIndex: vk_queue_family_ignored
		dstQueueFamilyIndex: vk_queue_family_ignored
		image:               image
		subresourceRange:    C.VkImageSubresourceRange{
			aspectMask: vk_image_aspect_color_bit
			levelCount: 1
			layerCount: 1
		}
	}
	C.vkCmdPipelineBarrier(command_buffer, src_stage, dst_stage, u32(0), u32(0),
		unsafe { nil }, u32(0), unsafe { nil }, u32(1), &barrier)
}

// image_copy_region describes a transfer of a whole texture.
fn image_copy_region(image VulkanImage) C.VkBufferImageCopy {
	return C.VkBufferImageCopy{
		imageSubresource: C.VkImageSubresourceLayers{
			aspectMask: vk_image_aspect_color_bit
			layerCount: 1
		}
		imageExtent:      C.VkExtent3D{
			width:  u32(image.width)
			height: u32(image.height)
			depth:  1
		}
	}
}

// create_texture allocates a 2D image in device-local memory, binds it and
// creates a color view for it. The image contents start undefined.
pub fn (mut b VulkanBackend) create_texture(width int, height int,
	format compute.TextureFormat) !int {
	if width <= 0 || height <= 0 {
		return error('compute.vulkan: texture dimensions must be positive, got ${width}x${height}')
	}
	format_value := match format {
		.rgba8_unorm { vk_format_r8g8b8a8_unorm }
		.r32_float { vk_format_r32_sfloat }
		.r32_uint { vk_format_r32_uint }
		.rgba32_float { vk_format_rgba32_sfloat }
	}
	create_info := C.VkImageCreateInfo{
		sType:         vk_structure_type_image_create_info
		imageType:     vk_image_type_2d
		format:        format_value
		extent:        C.VkExtent3D{
			width:  u32(width)
			height: u32(height)
			depth:  1
		}
		mipLevels:     1
		arrayLayers:   1
		samples:       1
		tiling:        vk_image_tiling_optimal
		usage:         vk_image_usage_transfer_src_bit | vk_image_usage_transfer_dst_bit |
			vk_image_usage_sampled_bit | vk_image_usage_storage_bit
		sharingMode:   vk_sharing_mode_exclusive
		initialLayout: vk_image_layout_undefined
	}
	mut image := u64(0)
	check_result(C.vkCreateImage(b.device, &create_info, unsafe { nil }, &image),
		'vkCreateImage')!
	mut memory := u64(0)
	mut view := u64(0)
	mut committed := false
	defer {
		if !committed {
			if view != u64(0) {
				C.vkDestroyImageView(b.device, view, unsafe { nil })
			}
			C.vkDestroyImage(b.device, image, unsafe { nil })
			if memory != u64(0) {
				C.vkFreeMemory(b.device, memory, unsafe { nil })
			}
		}
	}
	mut requirements := C.VkMemoryRequirements{}
	C.vkGetImageMemoryRequirements(b.device, image, &requirements)
	memory_type := b.memory_type_index(requirements.memoryTypeBits,
		vk_memory_property_device_local_bit)!
	allocate_info := C.VkMemoryAllocateInfo{
		sType:           vk_structure_type_memory_allocate_info
		allocationSize:  requirements.size
		memoryTypeIndex: memory_type
	}
	check_result(C.vkAllocateMemory(b.device, &allocate_info, unsafe { nil }, &memory),
		'vkAllocateMemory')!
	check_result(C.vkBindImageMemory(b.device, image, memory, 0), 'vkBindImageMemory')!
	view_info := C.VkImageViewCreateInfo{
		sType:            vk_structure_type_image_view_create_info
		image:            image
		viewType:         vk_image_view_type_2d
		format:           format_value
		components:       C.VkComponentMapping{
			r: vk_component_swizzle_identity
			g: vk_component_swizzle_identity
			b: vk_component_swizzle_identity
			a: vk_component_swizzle_identity
		}
		subresourceRange: C.VkImageSubresourceRange{
			aspectMask: vk_image_aspect_color_bit
			levelCount: 1
			layerCount: 1
		}
	}
	check_result(C.vkCreateImageView(b.device, &view_info, unsafe { nil }, &view),
		'vkCreateImageView')!
	id := b.next_id
	b.next_id++
	b.images[id] = VulkanImage{
		image:  image
		memory: memory
		view:   view
		width:  width
		height: height
		format: format
		layout: vk_image_layout_undefined
	}
	committed = true
	return id
}

// destroy_texture releases the view, image and memory of texture `id`. It
// refuses while a submitted event still references the texture.
pub fn (mut b VulkanBackend) destroy_texture(id int) ! {
	image := b.image_at(id)!
	for _, event in b.events {
		if id in event.textures {
			return error('compute.vulkan: texture ${id} is still used by a pending event')
		}
	}
	C.vkDestroyImageView(b.device, image.view, unsafe { nil })
	C.vkDestroyImage(b.device, image.image, unsafe { nil })
	C.vkFreeMemory(b.device, image.memory, unsafe { nil })
	b.images.delete(id)
}

// write_texture uploads one image worth of pixels through a staging buffer
// and leaves the texture readable by shaders.
pub fn (mut b VulkanBackend) write_texture(id int, data []u8) ! {
	mut image := b.image_at(id)!
	expected := image.width * image.height * image.format.bytes_per_texel()
	if data.len != expected {
		return error('compute.vulkan: texture ${id} upload has ${data.len} bytes, ' +
			'expected ${expected}')
	}
	staging := b.create_staging_buffer(data.len)!
	defer {
		b.destroy_staging_buffer(staging)
	}
	unsafe {
		vmemcpy(staging.mapped, data.data, data.len)
	}
	command_buffer := b.start_immediate()!
	mut submitted := false
	defer {
		if !submitted {
			C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
		}
	}
	buffer_barrier(command_buffer, staging.handle, vk_pipeline_stage_host,
		vk_pipeline_stage_transfer, vk_access_host_write, vk_access_transfer_read)
	image_barrier(command_buffer, image.image, image.layout,
		vk_image_layout_transfer_dst_optimal, vk_pipeline_stage_top_of_pipe,
		vk_pipeline_stage_transfer, u32(0), vk_access_transfer_write)
	region := image_copy_region(image)
	C.vkCmdCopyBufferToImage(command_buffer, staging.handle, image.image,
		vk_image_layout_transfer_dst_optimal, 1, &region)
	image_barrier(command_buffer, image.image, vk_image_layout_transfer_dst_optimal,
		vk_image_layout_general, vk_pipeline_stage_transfer,
		vk_pipeline_stage_compute_shader, vk_access_transfer_write,
		vk_access_shader_read | vk_access_shader_write)
	b.submit_immediate(command_buffer)!
	submitted = true
	C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
	image.layout = vk_image_layout_general
	b.images[id] = image
}

// read_texture copies texture `id` into host memory through a staging buffer
// and restores the layout it found.
pub fn (b &VulkanBackend) read_texture(id int) ![]u8 {
	image := b.image_at(id)!
	size := image.width * image.height * image.format.bytes_per_texel()
	staging := b.create_staging_buffer(size)!
	defer {
		b.destroy_staging_buffer(staging)
	}
	command_buffer := b.start_immediate()!
	mut submitted := false
	defer {
		if !submitted {
			C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
		}
	}
	has_contents := image.layout != vk_image_layout_undefined
	restore_stage := if has_contents {
		vk_pipeline_stage_compute_shader
	} else {
		vk_pipeline_stage_top_of_pipe
	}
	restore_access := if has_contents {
		vk_access_shader_read | vk_access_shader_write
	} else {
		u32(0)
	}
	image_barrier(command_buffer, image.image, image.layout,
		vk_image_layout_transfer_src_optimal, restore_stage, vk_pipeline_stage_transfer,
		restore_access, vk_access_transfer_read)
	region := image_copy_region(image)
	C.vkCmdCopyImageToBuffer(command_buffer, image.image, vk_image_layout_transfer_src_optimal,
		staging.handle, 1, &region)
	if has_contents {
		image_barrier(command_buffer, image.image, vk_image_layout_transfer_src_optimal,
			image.layout, vk_pipeline_stage_transfer, vk_pipeline_stage_compute_shader,
			vk_access_transfer_read, vk_access_shader_read | vk_access_shader_write)
	}
	buffer_barrier(command_buffer, staging.handle, vk_pipeline_stage_transfer,
		vk_pipeline_stage_host, vk_access_transfer_write, vk_access_host_read)
	b.submit_immediate(command_buffer)!
	submitted = true
	C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
	mut data := []u8{len: size}
	unsafe {
		vmemcpy(data.data, staging.mapped, size)
	}
	return data
}

// create_sampler creates a sampler from `desc` and returns its id.
pub fn (mut b VulkanBackend) create_sampler(desc compute.SamplerDesc) !int {
	filter := match desc.filter {
		.nearest { vk_filter_nearest }
		.linear { vk_filter_linear }
	}
	address := match desc.address {
		.clamp_to_edge { vk_sampler_address_mode_clamp_to_edge }
		.repeat { vk_sampler_address_mode_repeat }
		.mirror_repeat { vk_sampler_address_mode_mirrored_repeat }
	}
	create_info := C.VkSamplerCreateInfo{
		sType:        vk_structure_type_sampler_create_info
		magFilter:    filter
		minFilter:    filter
		mipmapMode:   vk_sampler_mipmap_mode_nearest
		addressModeU: address
		addressModeV: address
		addressModeW: address
		maxLod:       0
	}
	mut handle := u64(0)
	check_result(C.vkCreateSampler(b.device, &create_info, unsafe { nil }, &handle),
		'vkCreateSampler')!
	id := b.next_id
	b.next_id++
	b.samplers[id] = handle
	return id
}

// destroy_sampler releases sampler `id`. It refuses while a submitted event
// still references the sampler.
pub fn (mut b VulkanBackend) destroy_sampler(id int) ! {
	b.sampler_at(id)!
	for _, event in b.events {
		if id in event.samplers {
			return error('compute.vulkan: sampler ${id} is still used by a pending event')
		}
	}
	handle := b.samplers[id]
	C.vkDestroySampler(b.device, handle, unsafe { nil })
	b.samplers.delete(id)
}

// register_program stores compiled program metadata and returns its id.
pub fn (mut b VulkanBackend) register_program(metadata compute.ProgramMetadata) !int {
	id := b.next_id
	b.next_id++
	b.programs[id] = VulkanProgram{
		metadata: metadata
	}
	return id
}

// resource_named returns the descriptor resource called `name`.
fn (p VulkanPipeline) resource_named(name string) ?VulkanResource {
	for resource in p.resources {
		if resource.name == name {
			return resource
		}
	}
	return none
}

// descriptor_type_for maps a reflected resource kind and access to a Vulkan
// descriptor type.
fn descriptor_type_for(kind string, access string) u32 {
	if kind.contains('sampler') {
		return vk_descriptor_type_sampler
	}
	if kind.contains('texture') {
		if kind.starts_with('texture_storage_') || access.to_lower().contains('write') {
			return vk_descriptor_type_storage_image
		}
		return vk_descriptor_type_sampled_image
	}
	if kind.contains('uniform') || kind.contains('constant') {
		return vk_descriptor_type_uniform_buffer
	}
	return vk_descriptor_type_storage_buffer
}

// register_pipeline loads the SPIR-V artifact of `entry` and creates the
// compute pipeline, descriptor set and layouts it needs.
pub fn (mut b VulkanBackend) register_pipeline(program_id int, entry string) !int {
	program := b.programs[program_id] or {
		return error('compute.vulkan: unknown program id ${program_id}')
	}
	entry_info := program.metadata.entry_point(entry) or {
		return error('compute.vulkan: program ${program_id} has no entry point ${entry}')
	}
	target := program.metadata.target('spirv') or {
		return error('compute.vulkan: program ${program_id} has no spirv target')
	}
	mut code := []u32{}
	if target.artifact_bytes.len > 0 {
		if target.artifact_bytes.len % 4 != 0 {
			return error('compute.vulkan: in-memory SPIR-V artifact is not a multiple of 4 bytes')
		}
		code = []u32{len: target.artifact_bytes.len / 4}
		unsafe {
			vmemcpy(code.data, target.artifact_bytes.data, target.artifact_bytes.len)
		}
	} else {
		if program.metadata.base_dir == '' {
			return error('compute.vulkan: program metadata has no base directory; load it with ' +
				'compute.read_metadata or supply TargetInfo.artifact_bytes')
		}
		path := os.join_path(program.metadata.base_dir, target.artifact_path)
		source := os.read_file(path) or {
			return error('compute.vulkan: cannot read SPIR-V artifact ${path}: ${err.msg()}')
		}
		if source.len % 4 != 0 {
			return error('compute.vulkan: SPIR-V artifact ${path} is not a multiple of 4 bytes')
		}
		code = []u32{len: source.len / 4}
		unsafe {
			vmemcpy(code.data, source.str, source.len)
		}
	}
	mut group_count := 1
	for resource in entry_info.resources {
		if resource.binding < 0 {
			return error('compute.vulkan: resource ${resource.name} has negative binding')
		}
		if resource.group_or_set < 0 {
			return error('compute.vulkan: resource ${resource.name} has negative descriptor set')
		}
		if int(resource.group_or_set) + 1 > group_count {
			group_count = int(resource.group_or_set) + 1
		}
	}
	mut bindings := [][]C.VkDescriptorSetLayoutBinding{len: group_count, init: []C.VkDescriptorSetLayoutBinding{}}
	mut resources := []VulkanResource{cap: entry_info.resources.len}
	for resource in entry_info.resources {
		descriptor_type := descriptor_type_for(resource.kind, resource.access)
		bindings[resource.group_or_set] << C.VkDescriptorSetLayoutBinding{
			binding:         u32(resource.binding)
			descriptorType:  descriptor_type
			descriptorCount: 1
			stageFlags:      vk_shader_stage_compute_bit
		}
		resources << VulkanResource{
			name:            resource.name
			group:           u32(resource.group_or_set)
			binding:         u32(resource.binding)
			descriptor_type: descriptor_type
		}
	}
	shader_info := C.VkShaderModuleCreateInfo{
		sType:    vk_structure_type_shader_module_create_info
		codeSize: uint(source.len)
		pCode:    code.data
	}
	mut shader := u64(0)
	check_result(C.vkCreateShaderModule(b.device, &shader_info, unsafe { nil }, &shader),
		'vkCreateShaderModule')!
	mut set_layouts := []u64{len: group_count}
	mut pipeline_layout := u64(0)
	mut pipeline_handle := u64(0)
	mut committed := false
	defer {
		C.vkDestroyShaderModule(b.device, shader, unsafe { nil })
		if !committed {
			if pipeline_handle != u64(0) {
				C.vkDestroyPipeline(b.device, pipeline_handle, unsafe { nil })
			}
			if pipeline_layout != u64(0) {
				C.vkDestroyPipelineLayout(b.device, pipeline_layout, unsafe { nil })
			}
			for set_layout in set_layouts {
				if set_layout != u64(0) {
					C.vkDestroyDescriptorSetLayout(b.device, set_layout, unsafe { nil })
				}
			}
		}
	}
	for group in 0 .. group_count {
		set_layout_info := C.VkDescriptorSetLayoutCreateInfo{
			sType:        vk_structure_type_descriptor_set_layout_create_info
			bindingCount: u32(bindings[group].len)
			pBindings:    bindings[group].data
		}
		mut set_layout := u64(0)
		check_result(C.vkCreateDescriptorSetLayout(b.device, &set_layout_info, unsafe { nil },
			&set_layout), 'vkCreateDescriptorSetLayout')!
		set_layouts[group] = set_layout
	}
	layout_info := C.VkPipelineLayoutCreateInfo{
		sType:          vk_structure_type_pipeline_layout_create_info
		setLayoutCount: u32(set_layouts.len)
		pSetLayouts:    set_layouts.data
	}
	check_result(C.vkCreatePipelineLayout(b.device, &layout_info, unsafe { nil },
		&pipeline_layout), 'vkCreatePipelineLayout')!
	stage_info := C.VkPipelineShaderStageCreateInfo{
		sType:   vk_structure_type_pipeline_shader_stage_create_info
		stage:   vk_shader_stage_compute_bit
		@module: shader
		pName:   c'main'
	}
	pipeline_info := C.VkComputePipelineCreateInfo{
		sType:  vk_structure_type_compute_pipeline_create_info
		stage:  stage_info
		layout: pipeline_layout
	}
	check_result(C.vkCreateComputePipelines(b.device, u64(0), 1, &pipeline_info,
		unsafe { nil }, &pipeline_handle), 'vkCreateComputePipelines')!
	id := b.next_id
	b.next_id++
	b.pipelines[id] = VulkanPipeline{
		handle:      pipeline_handle
		layout:      pipeline_layout
		set_layouts: set_layouts
		resources:   resources
		group_count: group_count
	}
	committed = true
	return id
}

// destroy_program releases the program with `id`.
pub fn (mut b VulkanBackend) destroy_program(id int) ! {
	if id !in b.programs {
		return error('compute.vulkan: unknown program id ${id}')
	}
	b.programs.delete(id)
}

// destroy_pipeline releases the pipeline with `id` and its descriptor objects.
pub fn (mut b VulkanBackend) destroy_pipeline(id int) ! {
	pipeline := b.pipelines[id] or {
		return error('compute.vulkan: unknown pipeline id ${id}')
	}
	if b.events.len > 0 {
		return error('compute.vulkan: pipeline ${id} may still be used by pending work; ' +
			'wait for its event first')
	}
	C.vkDestroyPipeline(b.device, pipeline.handle, unsafe { nil })
	C.vkDestroyPipelineLayout(b.device, pipeline.layout, unsafe { nil })
	for set_layout in pipeline.set_layouts {
		C.vkDestroyDescriptorSetLayout(b.device, set_layout, unsafe { nil })
	}
	b.pipelines.delete(id)
}

// create_descriptor_pool allocates a descriptor pool sized for one descriptor
// set per dispatch in `commands`. It returns 0 when there is nothing to
// dispatch.
fn (b &VulkanBackend) create_descriptor_pool(commands []compute.Command) !u64 {
	mut dispatch_count := 0
	mut set_count := 0
	mut current_pipeline := -1
	mut storage_count := 0
	mut uniform_count := 0
	mut sampled_image_count := 0
	mut storage_image_count := 0
	mut sampler_count := 0
	for command in commands {
		match command.kind {
			.set_pipeline {
				current_pipeline = command.pipeline_id
			}
			.dispatch {
				dispatch_count++
				pipeline := b.pipelines[current_pipeline] or { continue }
				set_count += pipeline.group_count
				for resource in pipeline.resources {
					if resource.descriptor_type == vk_descriptor_type_uniform_buffer {
						uniform_count++
					} else if resource.descriptor_type == vk_descriptor_type_sampled_image {
						sampled_image_count++
					} else if resource.descriptor_type == vk_descriptor_type_storage_image {
						storage_image_count++
					} else if resource.descriptor_type == vk_descriptor_type_sampler {
						sampler_count++
					} else {
						storage_count++
					}
				}
			}
			.begin_pass, .bind_buffer, .bind_texture, .bind_sampler, .end_pass {}
		}
	}
	if dispatch_count == 0 {
		return u64(0)
	}
	mut pool_sizes := []C.VkDescriptorPoolSize{cap: 4}
	if storage_count > 0 {
		pool_sizes << C.VkDescriptorPoolSize{
			@type:           vk_descriptor_type_storage_buffer
			descriptorCount: u32(storage_count)
		}
	}
	if uniform_count > 0 {
		pool_sizes << C.VkDescriptorPoolSize{
			@type:           vk_descriptor_type_uniform_buffer
			descriptorCount: u32(uniform_count)
		}
	}
	if sampled_image_count > 0 {
		pool_sizes << C.VkDescriptorPoolSize{
			@type:           vk_descriptor_type_sampled_image
			descriptorCount: u32(sampled_image_count)
		}
	}
	if storage_image_count > 0 {
		pool_sizes << C.VkDescriptorPoolSize{
			@type:           vk_descriptor_type_storage_image
			descriptorCount: u32(storage_image_count)
		}
	}
	if sampler_count > 0 {
		pool_sizes << C.VkDescriptorPoolSize{
			@type:           vk_descriptor_type_sampler
			descriptorCount: u32(sampler_count)
		}
	}
	pool_info := C.VkDescriptorPoolCreateInfo{
		sType:         vk_structure_type_descriptor_pool_create_info
		maxSets:       u32(set_count)
		poolSizeCount: u32(pool_sizes.len)
		pPoolSizes:    pool_sizes.data
	}
	mut descriptor_pool := u64(0)
	check_result(C.vkCreateDescriptorPool(b.device, &pool_info, unsafe { nil },
		&descriptor_pool), 'vkCreateDescriptorPool')!
	return descriptor_pool
}

// record_commands records `commands` into `command_buffer`, allocating one
// descriptor set per dispatch from `descriptor_pool`, and returns the ids of
// the resources bound while recording. A buffer memory barrier orders each
// dispatch after the storage writes of the previous one.
fn (b &VulkanBackend) record_commands(command_buffer voidptr, commands []compute.Command,
	descriptor_pool u64) !VulkanRecordedResources {
	mut pipeline_id := -1
	mut bound_buffers := map[string]int{}
	mut bound_textures := map[string]int{}
	mut bound_samplers := map[string]int{}
	mut used := VulkanRecordedResources{}
	mut previous_barriers := []C.VkBufferMemoryBarrier{}
	mut previous_images := []C.VkImageMemoryBarrier{}

	mut dispatched := false
	for command in commands {
		match command.kind {
			.begin_pass, .end_pass {}
			.set_pipeline {
				pipeline_id = command.pipeline_id
			}
			.bind_buffer {
				if pipeline_id < 0 {
					return error('compute.vulkan: bind_buffer before set_pipeline')
				}
				pipeline := b.pipelines[pipeline_id] or {
					return error('compute.vulkan: unknown pipeline id ${pipeline_id}')
				}
				if command.buffer_id !in b.buffers {
					return error('compute.vulkan: unknown buffer id ${command.buffer_id}')
				}
				if _ := pipeline.resource_named(command.binding) {
					bound_buffers[command.binding] = command.buffer_id
					used.buffers << command.buffer_id
				} else {
					return error('compute.vulkan: pipeline ${pipeline_id} has no resource ' +
						command.binding)
				}
			}
			.bind_texture {
				if pipeline_id < 0 {
					return error('compute.vulkan: bind_texture before set_pipeline')
				}
				pipeline := b.pipelines[pipeline_id] or {
					return error('compute.vulkan: unknown pipeline id ${pipeline_id}')
				}
				if command.texture_id !in b.images {
					return error('compute.vulkan: unknown texture id ${command.texture_id}')
				}
				if b.images[command.texture_id].layout == vk_image_layout_undefined {
					return error('compute.vulkan: texture ${command.texture_id} has no contents; ' +
						'upload before binding')
				}
				if _ := pipeline.resource_named(command.binding) {
					bound_textures[command.binding] = command.texture_id
					used.textures << command.texture_id
				} else {
					return error('compute.vulkan: pipeline ${pipeline_id} has no resource ' +
						command.binding)
				}
			}
			.bind_sampler {
				if pipeline_id < 0 {
					return error('compute.vulkan: bind_sampler before set_pipeline')
				}
				pipeline := b.pipelines[pipeline_id] or {
					return error('compute.vulkan: unknown pipeline id ${pipeline_id}')
				}
				if command.sampler_id !in b.samplers {
					return error('compute.vulkan: unknown sampler id ${command.sampler_id}')
				}
				if _ := pipeline.resource_named(command.binding) {
					bound_samplers[command.binding] = command.sampler_id
					used.samplers << command.sampler_id
				} else {
					return error('compute.vulkan: pipeline ${pipeline_id} has no resource ' +
						command.binding)
				}
			}
			.dispatch {
				if pipeline_id < 0 {
					return error('compute.vulkan: dispatch before set_pipeline')
				}
				if bound_buffers.len == 0 && bound_textures.len == 0 && bound_samplers.len == 0 {
					return error('compute.vulkan: dispatch before binding any resource')
				}
				pipeline := b.pipelines[pipeline_id] or {
					return error('compute.vulkan: unknown pipeline id ${pipeline_id}')
				}
				mut buffer_names := []string{cap: bound_buffers.len}
				mut buffer_infos := []C.VkDescriptorBufferInfo{cap: bound_buffers.len}
				for name, buffer_id in bound_buffers {
					buffer := b.buffers[buffer_id] or {
						return error('compute.vulkan: unknown buffer id ${buffer_id}')
					}
					buffer_names << name
					buffer_infos << C.VkDescriptorBufferInfo{
						buffer: buffer.handle
						offset: 0
						range:  u64(buffer.size)
					}
				}
				mut image_names := []string{cap: bound_textures.len + bound_samplers.len}
				mut image_infos := []C.VkDescriptorImageInfo{cap: bound_textures.len + bound_samplers.len}
				for name, texture_id in bound_textures {
					image := b.images[texture_id] or {
						return error('compute.vulkan: unknown texture id ${texture_id}')
					}
					image_names << name
					image_infos << C.VkDescriptorImageInfo{
						imageView:   image.view
						imageLayout: vk_image_layout_general
					}
				}
				for name, sampler_id in bound_samplers {
					sampler := b.samplers[sampler_id] or {
						return error('compute.vulkan: unknown sampler id ${sampler_id}')
					}
					image_names << name
					image_infos << C.VkDescriptorImageInfo{
						sampler: sampler
					}
				}
				mut sets := []u64{len: pipeline.group_count}
				for group in 0 .. pipeline.group_count {
					mut set_layout := pipeline.set_layouts[group]
					allocate_info := C.VkDescriptorSetAllocateInfo{
						sType:              vk_structure_type_descriptor_set_allocate_info
						descriptorPool:     descriptor_pool
						descriptorSetCount: 1
						pSetLayouts:        &set_layout
					}
					mut descriptor_set := u64(0)
					check_result(C.vkAllocateDescriptorSets(b.device, &allocate_info,
						&descriptor_set), 'vkAllocateDescriptorSets')!
					sets[group] = descriptor_set
				}
				mut writes := []C.VkWriteDescriptorSet{cap: buffer_names.len + image_names.len}
				for i, name in buffer_names {
					resource := pipeline.resource_named(name) or {
						return error('compute.vulkan: pipeline ${pipeline_id} has no resource ${name}')
					}
					writes << C.VkWriteDescriptorSet{
						sType:           vk_structure_type_write_descriptor_set
						dstSet:          sets[resource.group]
						dstBinding:      resource.binding
						descriptorCount: 1
						descriptorType:  resource.descriptor_type
						pBufferInfo:     unsafe { &buffer_infos[i] }
					}
				}
				for i, name in image_names {
					resource := pipeline.resource_named(name) or {
						return error('compute.vulkan: pipeline ${pipeline_id} has no resource ${name}')
					}
					writes << C.VkWriteDescriptorSet{
						sType:           vk_structure_type_write_descriptor_set
						dstSet:          sets[resource.group]
						dstBinding:      resource.binding
						descriptorCount: 1
						descriptorType:  resource.descriptor_type
						pImageInfo:      unsafe { &image_infos[i] }
					}
				}
				C.vkUpdateDescriptorSets(b.device, u32(writes.len), writes.data, 0, unsafe { nil })
				if dispatched {
					C.vkCmdPipelineBarrier(command_buffer, vk_pipeline_stage_compute_shader,
						vk_pipeline_stage_compute_shader, u32(0), u32(0), unsafe { nil },
						u32(previous_barriers.len), previous_barriers.data,
						u32(previous_images.len), previous_images.data)
				}
				C.vkCmdBindPipeline(command_buffer, vk_pipeline_bind_point_compute, pipeline.handle)
				for group in 0 .. pipeline.group_count {
					mut set := sets[group]
					C.vkCmdBindDescriptorSets(command_buffer, vk_pipeline_bind_point_compute,
						pipeline.layout, u32(group), 1, &set, 0, unsafe { nil })
				}
				C.vkCmdDispatch(command_buffer, command.workgroups[0], command.workgroups[1],
					command.workgroups[2])
				previous_barriers = []C.VkBufferMemoryBarrier{cap: buffer_infos.len}
				for info in buffer_infos {
					previous_barriers << C.VkBufferMemoryBarrier{
						sType:               vk_structure_type_buffer_memory_barrier
						srcAccessMask:       vk_access_shader_write
						dstAccessMask:       vk_access_shader_read | vk_access_shader_write
						srcQueueFamilyIndex: vk_queue_family_ignored
						dstQueueFamilyIndex: vk_queue_family_ignored
						buffer:              info.buffer
						offset:              0
						size:                info.range
					}
				}
				previous_images = []C.VkImageMemoryBarrier{cap: bound_textures.len}
				for _, texture_id in bound_textures {
					image := b.images[texture_id] or { continue }
					previous_images << C.VkImageMemoryBarrier{
						sType:               vk_structure_type_image_memory_barrier
						srcAccessMask:       vk_access_shader_write
						dstAccessMask:       vk_access_shader_read | vk_access_shader_write
						oldLayout:           vk_image_layout_general
						newLayout:           vk_image_layout_general
						srcQueueFamilyIndex: vk_queue_family_ignored
						dstQueueFamilyIndex: vk_queue_family_ignored
						image:               image.image
						subresourceRange:    C.VkImageSubresourceRange{
							aspectMask: vk_image_aspect_color_bit
							levelCount: 1
							layerCount: 1
						}
					}
				}
				dispatched = true
				bound_buffers = map[string]int{}
				bound_textures = map[string]int{}
				bound_samplers = map[string]int{}
			}
		}
	}
	return used
}

// submit records `commands` into a command buffer, submits it and returns the
// id of the event that completes when the GPU is done.
pub fn (mut b VulkanBackend) submit(commands []compute.Command) !int {
	allocate_info := C.VkCommandBufferAllocateInfo{
		sType:              vk_structure_type_command_buffer_allocate_info
		commandPool:        b.command_pool
		level:              vk_command_buffer_level_primary
		commandBufferCount: 1
	}
	mut command_buffer := voidptr(0)
	check_result(C.vkAllocateCommandBuffers(b.device, &allocate_info, &command_buffer),
		'vkAllocateCommandBuffers')!
	mut submitted := false
	mut begun := false
	mut ended := false
	defer {
		if !submitted {
			if begun && !ended {
				C.vkEndCommandBuffer(command_buffer)
			}
			C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &command_buffer)
		}
	}
	begin_info := C.VkCommandBufferBeginInfo{
		sType: vk_structure_type_command_buffer_begin_info
	}
	check_result(C.vkBeginCommandBuffer(command_buffer, &begin_info),
		'vkBeginCommandBuffer')!
	begun = true
	descriptor_pool := b.create_descriptor_pool(commands)!
	mut pool_owned := true
	defer {
		if pool_owned && descriptor_pool != u64(0) {
			C.vkDestroyDescriptorPool(b.device, descriptor_pool, unsafe { nil })
		}
	}
	used := b.record_commands(command_buffer, commands, descriptor_pool)!
	check_result(C.vkEndCommandBuffer(command_buffer), 'vkEndCommandBuffer')!
	ended = true
	fence_info := C.VkFenceCreateInfo{
		sType: vk_structure_type_fence_create_info
	}
	mut fence := u64(0)
	check_result(C.vkCreateFence(b.device, &fence_info, unsafe { nil }, &fence),
		'vkCreateFence')!
	mut fence_ready := false
	defer {
		if !fence_ready {
			C.vkDestroyFence(b.device, fence, unsafe { nil })
		}
	}
	submit_info := C.VkSubmitInfo{
		sType:              vk_structure_type_submit_info
		commandBufferCount: 1
		pCommandBuffers:    &command_buffer
	}
	check_result(C.vkQueueSubmit(b.queue, 1, &submit_info, fence), 'vkQueueSubmit')!
	fence_ready = true
	submitted = true
	id := b.next_event_id
	b.next_event_id++
	b.events[id] = VulkanEvent{
		fence:           fence
		command_buffer:  command_buffer
		descriptor_pool: descriptor_pool
		buffers:         used.buffers
		textures:        used.textures
		samplers:        used.samplers
	}
	pool_owned = false
	return id
}

// wait_event blocks until event `id` completes and then releases its fence and
// command buffer.
pub fn (mut b VulkanBackend) wait_event(id int) ! {
	mut event := b.events[id] or { return error('compute.vulkan: unknown event id ${id}') }
	check_result(C.vkWaitForFences(b.device, 1, &event.fence, 1, u64(0xFFFFFFFFFFFFFFFF)),
		'vkWaitForFences')!
	C.vkDestroyFence(b.device, event.fence, unsafe { nil })
	if event.descriptor_pool != u64(0) {
		C.vkDestroyDescriptorPool(b.device, event.descriptor_pool, unsafe { nil })
	}
	C.vkFreeCommandBuffers(b.device, b.command_pool, 1, &event.command_buffer)
	b.events.delete(id)
}

// close waits for outstanding work and destroys every object the backend owns.
pub fn (mut b VulkanBackend) close() ! {
	mut event_ids := []int{}
	for id, _ in b.events {
		event_ids << id
	}
	for id in event_ids {
		b.wait_event(id)!
	}
	check_result(C.vkDeviceWaitIdle(b.device), 'vkDeviceWaitIdle')!
	mut pipeline_ids := []int{}
	for id, _ in b.pipelines {
		pipeline_ids << id
	}
	for id in pipeline_ids {
		b.destroy_pipeline(id)!
	}
	mut program_ids := []int{}
	for id, _ in b.programs {
		program_ids << id
	}
	for id in program_ids {
		b.destroy_program(id)!
	}
	mut buffer_ids := []int{}
	for id, _ in b.buffers {
		buffer_ids << id
	}
	for id in buffer_ids {
		b.destroy_buffer(id)!
	}
	mut texture_ids := []int{}
	for id, _ in b.images {
		texture_ids << id
	}
	for id in texture_ids {
		b.destroy_texture(id)!
	}
	mut sampler_ids := []int{}
	for id, _ in b.samplers {
		sampler_ids << id
	}
	for id in sampler_ids {
		b.destroy_sampler(id)!
	}
	C.vkDestroyCommandPool(b.device, b.command_pool, unsafe { nil })
	C.vkDestroyDevice(b.device, unsafe { nil })
	C.vkDestroyInstance(b.instance, unsafe { nil })
}
