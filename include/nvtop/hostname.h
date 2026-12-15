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

#ifndef NVTOP_HOSTNAME_H__
#define NVTOP_HOSTNAME_H__

#include <stdbool.h>

// The name of this machine, which nvtop writes in its snapshots and shows at
// the end of the shortcut bar when asked: NVTOP_HOSTNAME when not empty, else
// gethostname. Empty when the name is unknown. Resolved once, on the first
// call.
const char *local_hostname(void);

// Whether NVTOP_HOSTNAME names this machine: the interface then shows the name
bool hostname_overridden(void);

#endif // NVTOP_HOSTNAME_H__
