// The Vulkan calls which Haskell would have to bind one by one: images that the
// CPU writes and Godot samples, and DMA-BUFs imported as images. They are made on
// the device which Godot renders with.

#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/sysmacros.h>
#include <unistd.h>
#include <vulkan/vulkan.h>

static VkInstance instance;
static VkPhysicalDevice physical;
static VkDevice device;
static VkPhysicalDeviceMemoryProperties memory_properties;

static PFN_vkGetPhysicalDeviceProperties2 get_properties2;
static PFN_vkCreateImage create_image;
static PFN_vkDestroyImage destroy_image;
static PFN_vkGetImageMemoryRequirements get_requirements;
static PFN_vkAllocateMemory allocate_memory;
static PFN_vkFreeMemory free_memory;
static PFN_vkBindImageMemory bind_memory;
static PFN_vkMapMemory map_memory;
static PFN_vkGetImageSubresourceLayout get_layout;
static PFN_vkGetMemoryFdPropertiesKHR get_fd_properties;
static PFN_vkGetMemoryFdKHR get_memory_fd;
static PFN_vkDeviceWaitIdle wait_idle;

// The B, G, R, A bytes of a little-endian ARGB8888 pixel
#define GDVK_FORMAT VK_FORMAT_B8G8R8A8_UNORM

// Takes over the device of Godot, given by the handles which its
// RenderingDevice reports. Returns 0 on success.
int gdvk_init(void *instance_handle, void *physical_handle, void *device_handle) {
  instance = (VkInstance)instance_handle;
  physical = (VkPhysicalDevice)physical_handle;
  device = (VkDevice)device_handle;
  // Godot has loaded the library already, so this finds the same one
  void *library = dlopen("libvulkan.so.1", RTLD_NOW | RTLD_NOLOAD);
  if (!library)
    return 1;
  PFN_vkGetInstanceProcAddr gipa = (PFN_vkGetInstanceProcAddr)dlsym(library, "vkGetInstanceProcAddr");
  if (!gipa)
    return 2;
  PFN_vkGetDeviceProcAddr gdpa = (PFN_vkGetDeviceProcAddr)gipa(instance, "vkGetDeviceProcAddr");
  PFN_vkGetPhysicalDeviceMemoryProperties memory = (PFN_vkGetPhysicalDeviceMemoryProperties)gipa(
      instance, "vkGetPhysicalDeviceMemoryProperties");
  get_properties2 = (PFN_vkGetPhysicalDeviceProperties2)gipa(instance, "vkGetPhysicalDeviceProperties2");
  if (!gdpa || !memory)
    return 3;
#define LOAD(variable, type, name) \
  variable = (type)gdpa(device, name); \
  if (!variable) return 4;
  LOAD(create_image, PFN_vkCreateImage, "vkCreateImage")
  LOAD(destroy_image, PFN_vkDestroyImage, "vkDestroyImage")
  LOAD(get_requirements, PFN_vkGetImageMemoryRequirements, "vkGetImageMemoryRequirements")
  LOAD(allocate_memory, PFN_vkAllocateMemory, "vkAllocateMemory")
  LOAD(free_memory, PFN_vkFreeMemory, "vkFreeMemory")
  LOAD(bind_memory, PFN_vkBindImageMemory, "vkBindImageMemory")
  LOAD(map_memory, PFN_vkMapMemory, "vkMapMemory")
  LOAD(get_layout, PFN_vkGetImageSubresourceLayout, "vkGetImageSubresourceLayout")
  LOAD(wait_idle, PFN_vkDeviceWaitIdle, "vkDeviceWaitIdle")
#undef LOAD
  // Only needed to import DMA-BUFs
  get_fd_properties = (PFN_vkGetMemoryFdPropertiesKHR)gdpa(device, "vkGetMemoryFdPropertiesKHR");
  get_memory_fd = (PFN_vkGetMemoryFdKHR)gdpa(device, "vkGetMemoryFdKHR");
  memory(physical, &memory_properties);
  return 0;
}

// The first render node of the system, for a device which is not on a DRM device
// (software rendering). Clients may allocate on any device then.
static uint64_t first_render_node(void) {
  char path[32];
  for (int i = 128; i < 192; i++) {
    snprintf(path, sizeof path, "/dev/dri/renderD%d", i);
    struct stat status;
    if (stat(path, &status) == 0 && S_ISCHR(status.st_mode))
      return status.st_rdev;
  }
  return 0;
}

// The number of the DRM device (@dev_t@) which the GPU of Godot is on. If it is
// not on one, the first render node there is, or 0 if there is none.
uint64_t gdvk_render_node(void) {
  if (!get_properties2)
    return first_render_node();
  VkPhysicalDeviceDrmPropertiesEXT drm = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_DRM_PROPERTIES_EXT};
  VkPhysicalDeviceProperties2 properties = {.sType = VK_STRUCTURE_TYPE_PHYSICAL_DEVICE_PROPERTIES_2,
                                            .pNext = &drm};
  get_properties2(physical, &properties);
  if (!drm.hasRender)
    return first_render_node();
  return makedev((unsigned)drm.renderMajor, (unsigned)drm.renderMinor);
}

// Waits for the GPU of Godot to finish its work, so that images can be freed.
void gdvk_wait_idle(void) {
  if (wait_idle)
    wait_idle(device);
}

static uint32_t find_memory_type(uint32_t allowed, VkMemoryPropertyFlags wanted) {
  for (uint32_t i = 0; i < memory_properties.memoryTypeCount; i++)
    if ((allowed & (1u << i)) && (memory_properties.memoryTypes[i].propertyFlags & wanted) == wanted)
      return i;
  return UINT32_MAX;
}

static VkImageCreateInfo image_info(uint32_t width, uint32_t height, const void *next) {
  VkImageCreateInfo info = {.sType = VK_STRUCTURE_TYPE_IMAGE_CREATE_INFO,
                            .pNext = next,
                            .imageType = VK_IMAGE_TYPE_2D,
                            .format = GDVK_FORMAT,
                            .extent = {width, height, 1},
                            .mipLevels = 1,
                            .arrayLayers = 1,
                            .samples = VK_SAMPLE_COUNT_1_BIT,
                            .tiling = VK_IMAGE_TILING_LINEAR,
                            .usage = VK_IMAGE_USAGE_SAMPLED_BIT | VK_IMAGE_USAGE_TRANSFER_SRC_BIT,
                            .sharingMode = VK_SHARING_MODE_EXCLUSIVE,
                            .initialLayout = VK_IMAGE_LAYOUT_UNDEFINED};
  return info;
}

// An image in memory which the CPU can write and the GPU can sample, with its
// memory mapped for good. `pitch` is the number of bytes from a row to the next.
// Returns 0 on success.
int gdvk_host_image(uint32_t width, uint32_t height, uint64_t *image, uint64_t *memory,
                    void **pixels, uint32_t *pitch) {
  VkImageCreateInfo info = image_info(width, height, NULL);
  VkImage handle;
  if (create_image(device, &info, NULL, &handle))
    return 1;
  VkMemoryRequirements requirements;
  get_requirements(device, handle, &requirements);
  uint32_t type = find_memory_type(requirements.memoryTypeBits,
                                   VK_MEMORY_PROPERTY_HOST_VISIBLE_BIT | VK_MEMORY_PROPERTY_HOST_COHERENT_BIT);
  VkDeviceMemory allocation;
  VkMemoryAllocateInfo allocate = {.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
                                   .allocationSize = requirements.size,
                                   .memoryTypeIndex = type};
  if (type == UINT32_MAX || allocate_memory(device, &allocate, NULL, &allocation)) {
    destroy_image(device, handle, NULL);
    return 2;
  }
  void *mapped;
  if (bind_memory(device, handle, allocation, 0) ||
      map_memory(device, allocation, 0, VK_WHOLE_SIZE, 0, &mapped)) {
    free_memory(device, allocation, NULL);
    destroy_image(device, handle, NULL);
    return 3;
  }
  VkImageSubresource subresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0};
  VkSubresourceLayout layout;
  get_layout(device, handle, &subresource, &layout);
  *image = (uint64_t)handle;
  *memory = (uint64_t)allocation;
  *pixels = (uint8_t *)mapped + layout.offset;
  *pitch = (uint32_t)layout.rowPitch;
  return 0;
}

// Imports a DMA-BUF of the linear layout as an image. The file descriptor is
// duplicated, so the caller keeps its own. The rows of the image have to be as
// far apart as those of the buffer, so the image is as wide as `stride` says,
// which `allocated_width` reports. Returns 0 on success.
int gdvk_import_dmabuf(int fd, uint32_t width, uint32_t height, uint32_t stride,
                       uint64_t offset, uint64_t *image, uint64_t *memory,
                       uint32_t *allocated_width) {
  if (!get_fd_properties || stride % 4 != 0 || offset != 0)
    return 1;
  uint32_t full_width = stride / 4;
  if (full_width < width)
    return 2;
  VkExternalMemoryImageCreateInfo external = {
      .sType = VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_IMAGE_CREATE_INFO,
      .handleTypes = VK_EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT};
  VkImageCreateInfo info = image_info(full_width, height, &external);
  VkImage handle;
  if (create_image(device, &info, NULL, &handle))
    return 3;
  VkImageSubresource subresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0};
  VkSubresourceLayout layout;
  get_layout(device, handle, &subresource, &layout);
  if (layout.rowPitch != stride) {
    destroy_image(device, handle, NULL);
    return 4;
  }
  VkMemoryRequirements requirements;
  get_requirements(device, handle, &requirements);
  VkMemoryFdPropertiesKHR fd_properties = {.sType = VK_STRUCTURE_TYPE_MEMORY_FD_PROPERTIES_KHR};
  int own = dup(fd);
  if (own < 0 || get_fd_properties(device, VK_EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT, own, &fd_properties)) {
    if (own >= 0) close(own);
    destroy_image(device, handle, NULL);
    return 5;
  }
  uint32_t type = find_memory_type(requirements.memoryTypeBits & fd_properties.memoryTypeBits, 0);
  VkMemoryDedicatedAllocateInfo dedicated = {.sType = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO,
                                             .image = handle};
  VkImportMemoryFdInfoKHR import = {.sType = VK_STRUCTURE_TYPE_IMPORT_MEMORY_FD_INFO_KHR,
                                    .pNext = &dedicated,
                                    .handleType = VK_EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT,
                                    .fd = own};
  VkMemoryAllocateInfo allocate = {.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
                                   .pNext = &import,
                                   .allocationSize = requirements.size,
                                   .memoryTypeIndex = type};
  VkDeviceMemory allocation;
  // On success the memory owns the descriptor
  if (type == UINT32_MAX || allocate_memory(device, &allocate, NULL, &allocation)) {
    close(own);
    destroy_image(device, handle, NULL);
    return 6;
  }
  if (bind_memory(device, handle, allocation, 0)) {
    free_memory(device, allocation, NULL);
    destroy_image(device, handle, NULL);
    return 7;
  }
  *image = (uint64_t)handle;
  *memory = (uint64_t)allocation;
  *allocated_width = full_width;
  return 0;
}

// Frees an image and its memory. The GPU must be done with them.
void gdvk_destroy(uint64_t image, uint64_t memory) {
  destroy_image(device, (VkImage)image, NULL);
  free_memory(device, (VkDeviceMemory)memory, NULL);
}

// Finds out whether this GPU takes a DMA-BUF as an image, by making a buffer which
// can be exported on the device of Godot, exporting it, and importing it again.
// A client which draws with the GPU will hand over buffers which are like it. If
// this fails, the compositor should not offer DMA-BUFs: the clients then draw in
// shared memory. Returns 0 if the import works.
int gdvk_probe_dmabuf(void) {
  if (!get_memory_fd || !get_fd_properties)
    return 1;
  VkExternalMemoryImageCreateInfo external = {
      .sType = VK_STRUCTURE_TYPE_EXTERNAL_MEMORY_IMAGE_CREATE_INFO,
      .handleTypes = VK_EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT};
  VkImageCreateInfo info = image_info(64, 64, &external);
  VkImage image;
  if (create_image(device, &info, NULL, &image))
    return 2;
  VkImageSubresource subresource = {VK_IMAGE_ASPECT_COLOR_BIT, 0, 0};
  VkSubresourceLayout layout;
  get_layout(device, image, &subresource, &layout);
  VkMemoryRequirements requirements;
  get_requirements(device, image, &requirements);
  uint32_t type = find_memory_type(requirements.memoryTypeBits, 0);
  VkMemoryDedicatedAllocateInfo dedicated = {.sType = VK_STRUCTURE_TYPE_MEMORY_DEDICATED_ALLOCATE_INFO,
                                             .image = image};
  VkExportMemoryAllocateInfo export_info = {.sType = VK_STRUCTURE_TYPE_EXPORT_MEMORY_ALLOCATE_INFO,
                                            .pNext = &dedicated,
                                            .handleTypes = VK_EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT};
  VkMemoryAllocateInfo allocate = {.sType = VK_STRUCTURE_TYPE_MEMORY_ALLOCATE_INFO,
                                   .pNext = &export_info,
                                   .allocationSize = requirements.size,
                                   .memoryTypeIndex = type};
  VkDeviceMemory memory;
  if (type == UINT32_MAX || allocate_memory(device, &allocate, NULL, &memory)) {
    destroy_image(device, image, NULL);
    return 3;
  }
  int code = 4;
  int fd = -1;
  VkMemoryGetFdInfoKHR get = {.sType = VK_STRUCTURE_TYPE_MEMORY_GET_FD_INFO_KHR,
                              .memory = memory,
                              .handleType = VK_EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT};
  if (bind_memory(device, image, memory, 0) == 0 && get_memory_fd(device, &get, &fd) == 0) {
    uint64_t imported_image, imported_memory;
    uint32_t allocated_width;
    if (gdvk_import_dmabuf(fd, 64, 64, (uint32_t)layout.rowPitch, 0, &imported_image,
                           &imported_memory, &allocated_width) == 0) {
      gdvk_destroy(imported_image, imported_memory);
      code = 0;
    }
    close(fd);
  }
  destroy_image(device, image, NULL);
  free_memory(device, memory, NULL);
  return code;
}
