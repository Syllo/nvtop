#include "nvtop/extract_gpuinfo_amdgpu_pm.h"

#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

bool amdgpu_read_sysfs_line(int directory, const char *attribute, char *value, size_t capacity) {
  if (directory < 0 || capacity < 2)
    return false;
  int fd = openat(directory, attribute, O_RDONLY | O_CLOEXEC);
  if (fd < 0)
    return false;
  ssize_t length = read(fd, value, capacity - 1);
  close(fd);
  if (length <= 0 || (size_t)length == capacity - 1)
    return false;
  while (length && isspace((unsigned char)value[length - 1]))
    --length;
  value[length] = '\0';
  return length > 0;
}

static struct amdgpu_pm_status amdgpu_read_pm_status(int device_directory) {
  struct amdgpu_pm_status status = {amdgpu_pm_unknown, true, 5000};
  char value[32];
  if (device_directory < 0)
    return status;

  if (!amdgpu_read_sysfs_line(device_directory, "power/runtime_status", value, sizeof(value))) {
    if (faccessat(device_directory, "power/runtime_status", F_OK, 0) < 0 && errno == ENOENT &&
        faccessat(device_directory, "power/control", F_OK, 0) < 0 && errno == ENOENT)
      return (struct amdgpu_pm_status){amdgpu_pm_active, false, 0};
    return status;
  }
  if (!strcmp(value, "suspended"))
    status.state = amdgpu_pm_suspended;
  else if (!strcmp(value, "suspending"))
    status.state = amdgpu_pm_suspending;
  else if (!strcmp(value, "resuming"))
    status.state = amdgpu_pm_resuming;
  else if (!strcmp(value, "unsupported"))
    return (struct amdgpu_pm_status){amdgpu_pm_active, false, 0};
  else if (!strcmp(value, "active"))
    status.state = amdgpu_pm_active;
  return status;
}

enum amdgpu_pm_state amdgpu_read_pm_state(int device_directory) {
  return amdgpu_read_pm_status(device_directory).state;
}

struct amdgpu_pm_status amdgpu_read_runtime_pm(int device_directory) {
  struct amdgpu_pm_status status = amdgpu_read_pm_status(device_directory);
  if (status.state != amdgpu_pm_active || !status.can_suspend)
    return status;

  char value[32];
  if (amdgpu_read_sysfs_line(device_directory, "power/control", value, sizeof(value)) && !strcmp(value, "on"))
    status.can_suspend = false;
  else if (amdgpu_read_sysfs_line(device_directory, "power/autosuspend_delay_ms", value, sizeof(value))) {
    char *end;
    errno = 0;
    long delay = strtol(value, &end, 10);
    if (!errno && end != value && !*end) {
      if (delay < 0)
        status.can_suspend = false;
      else if ((unsigned long)delay <= UINT_MAX)
        status.delay_ms = (unsigned)delay;
    }
  }
  return status;
}
