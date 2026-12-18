module vulkan

#include <vulkan/vulkan.h>

// Hand-written Vulkan C interop for the minimal compute backend.
// Only the types and entry points the backend uses are declared.

@[typedef]
pub struct C.VkExtent3D {
mut:
	width  u32
	height u32
	depth  u32
}

@[typedef]
pub struct C.VkApplicationInfo {
mut:
	sType              u32
	pNext              voidptr
	pApplicationName   voidptr
	applicationVersion u32
	pEngineName        voidptr
	engineVersion      u32
	apiVersion         u32
}

@[typedef]
pub struct C.VkInstanceCreateInfo {
mut:
	sType                   u32
	pNext                   voidptr
	flags                   u32
	pApplicationInfo        voidptr
	enabledLayerCount       u32
	ppEnabledLayerNames     voidptr
	enabledExtensionCount   u32
	ppEnabledExtensionNames voidptr
}

@[typedef]
pub struct C.VkMemoryHeap {
mut:
	size  u64
	flags u32
}

@[typedef]
pub struct C.VkMemoryType {
mut:
	propertyFlags u32
	heapIndex     u32
}

@[typedef]
pub struct C.VkPhysicalDeviceMemoryProperties {
mut:
	memoryTypeCount u32
	memoryTypes     [32]C.VkMemoryType
	memoryHeapCount u32
	memoryHeaps     [16]C.VkMemoryHeap
}

@[typedef]
pub struct C.VkQueueFamilyProperties {
mut:
	queueFlags                  u32
	queueCount                  u32
	timestampValidBits          u32
	minImageTransferGranularity C.VkExtent3D
}

@[typedef]
pub struct C.VkDeviceQueueCreateInfo {
mut:
	sType            u32
	pNext            voidptr
	flags            u32
	queueFamilyIndex u32
	queueCount       u32
	pQueuePriorities voidptr
}

@[typedef]
pub struct C.VkDeviceCreateInfo {
mut:
	sType                   u32
	pNext                   voidptr
	flags                   u32
	queueCreateInfoCount    u32
	pQueueCreateInfos       voidptr
	enabledLayerCount       u32
	ppEnabledLayerNames     voidptr
	enabledExtensionCount   u32
	ppEnabledExtensionNames voidptr
	pEnabledFeatures        voidptr
}

@[typedef]
pub struct C.VkBufferCreateInfo {
mut:
	sType                 u32
	pNext                 voidptr
	flags                 u32
	size                  u64
	usage                 u32
	sharingMode           u32
	queueFamilyIndexCount u32
	pQueueFamilyIndices   voidptr
}

@[typedef]
pub struct C.VkMemoryRequirements {
mut:
	size           u64
	alignment      u64
	memoryTypeBits u32
}

@[typedef]
pub struct C.VkMemoryAllocateInfo {
mut:
	sType           u32
	pNext           voidptr
	allocationSize  u64
	memoryTypeIndex u32
}

@[typedef]
pub struct C.VkDescriptorSetLayoutBinding {
mut:
	binding            u32
	descriptorType     u32
	descriptorCount    u32
	stageFlags         u32
	pImmutableSamplers voidptr
}

@[typedef]
pub struct C.VkDescriptorSetLayoutCreateInfo {
mut:
	sType        u32
	pNext        voidptr
	flags        u32
	bindingCount u32
	pBindings    voidptr
}

@[typedef]
pub struct C.VkDescriptorPoolSize {
mut:
	@type           u32
	descriptorCount u32
}

@[typedef]
pub struct C.VkDescriptorPoolCreateInfo {
mut:
	sType         u32
	pNext         voidptr
	flags         u32
	maxSets       u32
	poolSizeCount u32
	pPoolSizes    voidptr
}

@[typedef]
pub struct C.VkDescriptorSetAllocateInfo {
mut:
	sType              u32
	pNext              voidptr
	descriptorPool     u64
	descriptorSetCount u32
	pSetLayouts        voidptr
}

@[typedef]
pub struct C.VkDescriptorBufferInfo {
mut:
	buffer u64
	offset u64
	range  u64
}

@[typedef]
pub struct C.VkWriteDescriptorSet {
mut:
	sType            u32
	pNext            voidptr
	dstSet           u64
	dstBinding       u32
	dstArrayElement  u32
	descriptorCount  u32
	descriptorType   u32
	pImageInfo       voidptr
	pBufferInfo      voidptr
	pTexelBufferView voidptr
}

@[typedef]
pub struct C.VkPipelineLayoutCreateInfo {
mut:
	sType                  u32
	pNext                  voidptr
	flags                  u32
	setLayoutCount         u32
	pSetLayouts            voidptr
	pushConstantRangeCount u32
	pPushConstantRanges    voidptr
}

@[typedef]
pub struct C.VkShaderModuleCreateInfo {
mut:
	sType    u32
	pNext    voidptr
	flags    u32
	codeSize uint
	pCode    voidptr
}

@[typedef]
pub struct C.VkPipelineShaderStageCreateInfo {
mut:
	sType               u32
	pNext               voidptr
	flags               u32
	stage               u32
	@module             u64
	pName               voidptr
	pSpecializationInfo voidptr
}

@[typedef]
pub struct C.VkComputePipelineCreateInfo {
mut:
	sType              u32
	pNext              voidptr
	flags              u32
	stage              C.VkPipelineShaderStageCreateInfo
	layout             u64
	basePipelineHandle u64
	basePipelineIndex  i32
}

@[typedef]
pub struct C.VkCommandPoolCreateInfo {
mut:
	sType            u32
	pNext            voidptr
	flags            u32
	queueFamilyIndex u32
}

@[typedef]
pub struct C.VkCommandBufferAllocateInfo {
mut:
	sType              u32
	pNext              voidptr
	commandPool        u64
	level              u32
	commandBufferCount u32
}

@[typedef]
pub struct C.VkCommandBufferBeginInfo {
mut:
	sType            u32
	pNext            voidptr
	flags            u32
	pInheritanceInfo voidptr
}

@[typedef]
pub struct C.VkSubmitInfo {
mut:
	sType                u32
	pNext                voidptr
	waitSemaphoreCount   u32
	pWaitSemaphores      voidptr
	pWaitDstStageMask    voidptr
	commandBufferCount   u32
	pCommandBuffers      voidptr
	signalSemaphoreCount u32
	pSignalSemaphores    voidptr
}

@[typedef]
pub struct C.VkFenceCreateInfo {
mut:
	sType u32
	pNext voidptr
	flags u32
}

@[typedef]
pub struct C.VkBufferMemoryBarrier {
mut:
	sType               u32
	pNext               voidptr
	srcAccessMask       u32
	dstAccessMask       u32
	srcQueueFamilyIndex u32
	dstQueueFamilyIndex u32
	buffer              u64
	offset              u64
	size                u64
}

@[typedef]
pub struct C.VkBufferCopy {
mut:
	srcOffset u64
	dstOffset u64
	size      u64
}

@[typedef]
pub struct C.VkOffset3D {
mut:
	x i32
	y i32
	z i32
}

@[typedef]
pub struct C.VkImageSubresourceRange {
mut:
	aspectMask     u32
	baseMipLevel   u32
	levelCount     u32
	baseArrayLayer u32
	layerCount     u32
}

@[typedef]
pub struct C.VkImageCreateInfo {
mut:
	sType                 u32
	pNext                 voidptr
	flags                 u32
	imageType             u32
	format                u32
	extent                C.VkExtent3D
	mipLevels             u32
	arrayLayers           u32
	samples               u32
	tiling                u32
	usage                 u32
	sharingMode           u32
	queueFamilyIndexCount u32
	pQueueFamilyIndices   voidptr
	initialLayout         u32
}

@[typedef]
pub struct C.VkComponentMapping {
mut:
	r u32
	g u32
	b u32
	a u32
}

@[typedef]
pub struct C.VkImageViewCreateInfo {
mut:
	sType            u32
	pNext            voidptr
	flags            u32
	image            u64
	viewType         u32
	format           u32
	components       C.VkComponentMapping
	subresourceRange C.VkImageSubresourceRange
}

@[typedef]
pub struct C.VkSamplerCreateInfo {
mut:
	sType                   u32
	pNext                   voidptr
	flags                   u32
	magFilter               u32
	minFilter               u32
	mipmapMode              u32
	addressModeU            u32
	addressModeV            u32
	addressModeW            u32
	mipLodBias              f32
	anisotropyEnable        u32
	maxAnisotropy           f32
	compareEnable           u32
	compareOp               u32
	minLod                  f32
	maxLod                  f32
	borderColor             u32
	unnormalizedCoordinates u32
}

@[typedef]
pub struct C.VkDescriptorImageInfo {
mut:
	sampler     u64
	imageView   u64
	imageLayout u32
}

@[typedef]
pub struct C.VkImageSubresourceLayers {
mut:
	aspectMask     u32
	mipLevel       u32
	baseArrayLayer u32
	layerCount     u32
}

@[typedef]
pub struct C.VkBufferImageCopy {
mut:
	bufferOffset      u64
	bufferRowLength   u32
	bufferImageHeight u32
	imageSubresource  C.VkImageSubresourceLayers
	imageOffset       C.VkOffset3D
	imageExtent       C.VkExtent3D
}

@[typedef]
pub struct C.VkImageMemoryBarrier {
mut:
	sType               u32
	pNext               voidptr
	srcAccessMask       u32
	dstAccessMask       u32
	oldLayout           u32
	newLayout           u32
	srcQueueFamilyIndex u32
	dstQueueFamilyIndex u32
	image               u64
	subresourceRange    C.VkImageSubresourceRange
}

// vkCreateInstance creates a Vulkan instance.
fn C.vkCreateInstance(pCreateInfo voidptr, pAllocator voidptr, pInstance voidptr) i32

// vkDestroyInstance destroys a Vulkan instance.
fn C.vkDestroyInstance(instance voidptr, pAllocator voidptr)

// vkEnumeratePhysicalDevices returns the physical devices available to an instance.
fn C.vkEnumeratePhysicalDevices(instance voidptr, pPhysicalDeviceCount voidptr,
	pPhysicalDevices voidptr) i32

// vkGetPhysicalDeviceQueueFamilyProperties fills in a device's queue family properties.
fn C.vkGetPhysicalDeviceQueueFamilyProperties(physicalDevice voidptr,
	pQueueFamilyPropertyCount voidptr, pQueueFamilyProperties voidptr)

// vkGetPhysicalDeviceMemoryProperties fills in a device's memory types and heaps.
fn C.vkGetPhysicalDeviceMemoryProperties(physicalDevice voidptr, pMemoryProperties voidptr)

// vkCreateDevice creates a logical device from a physical device.
fn C.vkCreateDevice(physicalDevice voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pDevice voidptr) i32

// vkGetDeviceQueue returns a queue from a logical device.
fn C.vkGetDeviceQueue(device voidptr, queueFamilyIndex u32, queueIndex u32, pQueue voidptr)

// vkDeviceWaitIdle waits until all queues of a device are idle.
fn C.vkDeviceWaitIdle(device voidptr) i32

// vkDestroyDevice destroys a logical device.
fn C.vkDestroyDevice(device voidptr, pAllocator voidptr)

// vkCreateBuffer creates a buffer.
fn C.vkCreateBuffer(device voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pBuffer voidptr) i32

// vkDestroyBuffer destroys a buffer.
fn C.vkDestroyBuffer(device voidptr, buffer u64, pAllocator voidptr)

// vkGetBufferMemoryRequirements returns the memory requirements of a buffer.
fn C.vkGetBufferMemoryRequirements(device voidptr, buffer u64, pMemoryRequirements voidptr)

// vkAllocateMemory allocates device memory.
fn C.vkAllocateMemory(device voidptr, pAllocateInfo voidptr, pAllocator voidptr,
	pMemory voidptr) i32

// vkFreeMemory frees device memory.
fn C.vkFreeMemory(device voidptr, memory u64, pAllocator voidptr)

// vkBindBufferMemory binds device memory to a buffer.
fn C.vkBindBufferMemory(device voidptr, buffer u64, memory u64, memoryOffset u64) i32

// vkMapMemory maps device memory into host address space.
fn C.vkMapMemory(device voidptr, memory u64, offset u64, size u64, flags u32,
	ppData voidptr) i32

// vkUnmapMemory unmaps device memory.
fn C.vkUnmapMemory(device voidptr, memory u64)

// vkCreateDescriptorSetLayout creates a descriptor set layout.
fn C.vkCreateDescriptorSetLayout(device voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pSetLayout voidptr) i32

// vkDestroyDescriptorSetLayout destroys a descriptor set layout.
fn C.vkDestroyDescriptorSetLayout(device voidptr, descriptorSetLayout u64, pAllocator voidptr)

// vkCreateDescriptorPool creates a descriptor pool.
fn C.vkCreateDescriptorPool(device voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pDescriptorPool voidptr) i32

// vkDestroyDescriptorPool destroys a descriptor pool.
fn C.vkDestroyDescriptorPool(device voidptr, descriptorPool u64, pAllocator voidptr)

// vkAllocateDescriptorSets allocates descriptor sets from a pool.
fn C.vkAllocateDescriptorSets(device voidptr, pAllocateInfo voidptr,
	pDescriptorSets voidptr) i32

// vkUpdateDescriptorSets writes descriptor sets.
fn C.vkUpdateDescriptorSets(device voidptr, descriptorWriteCount u32,
	pDescriptorWrites voidptr, descriptorCopyCount u32, pDescriptorCopies voidptr)

// vkCreatePipelineLayout creates a pipeline layout.
fn C.vkCreatePipelineLayout(device voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pPipelineLayout voidptr) i32

// vkDestroyPipelineLayout destroys a pipeline layout.
fn C.vkDestroyPipelineLayout(device voidptr, pipelineLayout u64, pAllocator voidptr)

// vkCreateShaderModule creates a shader module from SPIR-V code.
fn C.vkCreateShaderModule(device voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pShaderModule voidptr) i32

// vkDestroyShaderModule destroys a shader module.
fn C.vkDestroyShaderModule(device voidptr, shaderModule u64, pAllocator voidptr)

// vkCreateComputePipelines creates compute pipelines.
fn C.vkCreateComputePipelines(device voidptr, pipelineCache u64, createInfoCount u32,
	pCreateInfos voidptr, pAllocator voidptr, pPipelines voidptr) i32

// vkDestroyPipeline destroys a pipeline.
fn C.vkDestroyPipeline(device voidptr, pipeline u64, pAllocator voidptr)

// vkCreateCommandPool creates a command pool.
fn C.vkCreateCommandPool(device voidptr, pCreateInfo voidptr, pAllocator voidptr,
	pCommandPool voidptr) i32

// vkDestroyCommandPool destroys a command pool.
fn C.vkDestroyCommandPool(device voidptr, commandPool u64, pAllocator voidptr)

// vkAllocateCommandBuffers allocates command buffers from a pool.
fn C.vkAllocateCommandBuffers(device voidptr, pAllocateInfo voidptr,
	pCommandBuffers voidptr) i32

// vkFreeCommandBuffers frees command buffers.
fn C.vkFreeCommandBuffers(device voidptr, commandPool u64, commandBufferCount u32,
	pCommandBuffers voidptr)

// vkBeginCommandBuffer starts recording a command buffer.
fn C.vkBeginCommandBuffer(commandBuffer voidptr, pBeginInfo voidptr) i32

// vkEndCommandBuffer finishes recording a command buffer.
fn C.vkEndCommandBuffer(commandBuffer voidptr) i32

// vkCmdBindPipeline binds a pipeline to a command buffer.
fn C.vkCmdBindPipeline(commandBuffer voidptr, pipelineBindPoint u32, pipeline u64)

// vkCmdBindDescriptorSets binds descriptor sets to a command buffer.
fn C.vkCmdBindDescriptorSets(commandBuffer voidptr, pipelineBindPoint u32, layout u64,
	firstSet u32, descriptorSetCount u32, pDescriptorSets voidptr, dynamicOffsetCount u32,
	pDynamicOffsets voidptr)

// vkCmdDispatch records a compute dispatch.
fn C.vkCmdDispatch(commandBuffer voidptr, groupCountX u32, groupCountY u32, groupCountZ u32)

// vkCmdPipelineBarrier records a pipeline barrier.
fn C.vkCmdPipelineBarrier(commandBuffer voidptr, srcStageMask u32, dstStageMask u32,
	dependencyFlags u32, memoryBarrierCount u32, pMemoryBarriers voidptr,
	bufferMemoryBarrierCount u32, pBufferMemoryBarriers voidptr,
	imageMemoryBarrierCount u32, pImageMemoryBarriers voidptr)

// vkCmdCopyBuffer copies data between buffers.
fn C.vkCmdCopyBuffer(commandBuffer voidptr, srcBuffer u64, dstBuffer u64, regionCount u32,
	pRegions voidptr)

// vkCreateImage creates an image.
fn C.vkCreateImage(device voidptr, pCreateInfo voidptr, pAllocator voidptr, pImage voidptr) i32

// vkDestroyImage destroys an image.
fn C.vkDestroyImage(device voidptr, image u64, pAllocator voidptr)

// vkGetImageMemoryRequirements returns the memory requirements of an image.
fn C.vkGetImageMemoryRequirements(device voidptr, image u64, pMemoryRequirements voidptr)

// vkBindImageMemory binds device memory to an image.
fn C.vkBindImageMemory(device voidptr, image u64, memory u64, memoryOffset u64) i32

// vkCreateImageView creates a view of an image.
fn C.vkCreateImageView(device voidptr, pCreateInfo voidptr, pAllocator voidptr, pView voidptr) i32

// vkDestroyImageView destroys an image view.
fn C.vkDestroyImageView(device voidptr, imageView u64, pAllocator voidptr)

// vkCreateSampler creates a sampler.
fn C.vkCreateSampler(device voidptr, pCreateInfo voidptr, pAllocator voidptr, pSampler voidptr) i32

// vkDestroySampler destroys a sampler.
fn C.vkDestroySampler(device voidptr, sampler u64, pAllocator voidptr)

// vkCmdCopyBufferToImage copies a buffer into an image.
fn C.vkCmdCopyBufferToImage(commandBuffer voidptr, srcBuffer u64, dstImage u64, dstImageLayout u32,
	regionCount u32, pRegions voidptr)

// vkCmdCopyImageToBuffer copies an image into a buffer.
fn C.vkCmdCopyImageToBuffer(commandBuffer voidptr, srcImage u64, srcImageLayout u32, dstBuffer u64,
	regionCount u32, pRegions voidptr)

// vkQueueSubmit submits command buffers to a queue.
fn C.vkQueueSubmit(queue voidptr, submitCount u32, pSubmits voidptr, fence u64) i32

// vkCreateFence creates a fence.
fn C.vkCreateFence(device voidptr, pCreateInfo voidptr, pAllocator voidptr, pFence voidptr) i32

// vkDestroyFence destroys a fence.
fn C.vkDestroyFence(device voidptr, fence u64, pAllocator voidptr)

// vkWaitForFences waits for fences to signal.
fn C.vkWaitForFences(device voidptr, fenceCount u32, pFences voidptr, waitAll u32,
	timeout u64) i32

// vkResetFences resets fences to the unsignaled state.
fn C.vkResetFences(device voidptr, fenceCount u32, pFences voidptr) i32

// vkResetCommandBuffer resets a command buffer.
fn C.vkResetCommandBuffer(commandBuffer voidptr, flags u32) i32

// vkQueueWaitIdle waits until a queue is idle.
fn C.vkQueueWaitIdle(queue voidptr) i32
