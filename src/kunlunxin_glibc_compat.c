/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Bind stat/fstatat to the long-stable __xstat/__fxstatat family
 * (GLIBC_2.2.5/2.4): glibc 2.33 moved them to new symbol versions that
 * older glibc installations do not export, although the semantics are
 * identical. A single unversioned definition of each wrapper in this
 * translation unit captures every stat call made across nvtop; the dl*
 * side is handled by kunlunxin_glibc_compat.h. __libc_start_main is
 * cleared from the ELF afterwards (it is contributed by crt1.o, not by
 * our translation units) with patchelf --clear-symbol-version.
 */
#include <sys/stat.h>

int __xstat(int ver, const char *path, struct stat *st);
int __fxstatat(int ver, int fd, const char *path, struct stat *st, int flag);

int stat(const char *path, struct stat *st) { return __xstat(1, path, st); }
int fstatat(int fd, const char *path, struct stat *st, int flag) {
  return __fxstatat(1, fd, path, st, flag);
}
