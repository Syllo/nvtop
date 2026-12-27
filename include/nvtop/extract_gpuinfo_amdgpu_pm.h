#ifndef NVTOP_EXTRACT_GPUINFO_AMDGPU_PM_H_
#define NVTOP_EXTRACT_GPUINFO_AMDGPU_PM_H_

#include <stdbool.h>
#include <stddef.h>

enum amdgpu_pm_state {
  amdgpu_pm_unknown,
  amdgpu_pm_active,
  amdgpu_pm_suspending,
  amdgpu_pm_suspended,
  amdgpu_pm_resuming,
};

struct amdgpu_pm_status {
  enum amdgpu_pm_state state;
  bool can_suspend;
  unsigned delay_ms;
};

bool amdgpu_read_sysfs_line(int directory, const char *attribute, char *value, size_t capacity);
enum amdgpu_pm_state amdgpu_read_pm_state(int device_directory);
struct amdgpu_pm_status amdgpu_read_runtime_pm(int device_directory);

#endif
