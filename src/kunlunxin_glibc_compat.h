/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Force the dl* entry points to their GLIBC_2.2.5 versions (included at the
 * top of every translation unit, before dlfcn.h). glibc 2.34 moved these
 * from libdl into libc with new symbol versions, which machines running
 * older glibc cannot resolve; the 2.2.5 versions are exported by every
 * glibc release. See kunlunxin_glibc_compat.c for the stat/fstatat side.
 */
__asm__(".symver dlopen, dlopen@GLIBC_2.2.5");
__asm__(".symver dlsym, dlsym@GLIBC_2.2.5");
__asm__(".symver dlerror, dlerror@GLIBC_2.2.5");
__asm__(".symver dlclose, dlclose@GLIBC_2.2.5");
