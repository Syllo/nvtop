/*
 * Copyright (C) 2026 NVTOP contributors
 *
 * This file is part of Nvtop.
 *
 * Nvtop is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Nvtop is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop. If not, see <http://www.gnu.org/licenses/>.
 */

#include "nvtop/hostname.h"

#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

bool hostname_overridden(void) {
  const char *hostname_override = getenv("NVTOP_HOSTNAME");
  return hostname_override && hostname_override[0];
}

const char *local_hostname(void) {
  static char hostname[256];
  static bool resolved = false;
  if (!resolved) {
    if (hostname_overridden())
      snprintf(hostname, sizeof(hostname), "%s", getenv("NVTOP_HOSTNAME"));
    else if (gethostname(hostname, sizeof(hostname)) != 0)
      hostname[0] = '\0';
    // gethostname is allowed to truncate without terminating the string
    hostname[sizeof(hostname) - 1] = '\0';
    resolved = true;
  }
  return hostname;
}
