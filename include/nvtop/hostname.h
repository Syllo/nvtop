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

// The name of this machine as nvtop shows it at the end of the shortcut bar:
// NVTOP_HOSTNAME when set, else gethostname. Empty when NVTOP_HOSTNAME is set
// empty, which hides it, or the name is unknown. Resolved once, on the first
// call.
const char *local_hostname(void);

// The name of this machine as nvtop writes it in its snapshots: the same,
// but NVTOP_HOSTNAME set empty does not hide it. A reader needs it to tell
// the machines apart. Empty when the name is unknown.
const char *snapshot_hostname(void);

#endif // NVTOP_HOSTNAME_H__
