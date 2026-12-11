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

const char *local_hostname(void) {
  static char hostname[256];
  static int resolved = 0;
  if (!resolved) {
    const char *hostname_override = getenv("NVTOP_HOSTNAME");
    if (hostname_override)
      snprintf(hostname, sizeof(hostname), "%s", hostname_override);
    else if (gethostname(hostname, sizeof(hostname)) != 0)
      hostname[0] = '\0';
    // gethostname is allowed to truncate without terminating the string
    hostname[sizeof(hostname) - 1] = '\0';
    resolved = 1;
  }
  return hostname;
}
