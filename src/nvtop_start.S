/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Custom process entry point: binds __libc_start_main to its GLIBC_2.2.5
 * symbol version so the binary carries no GLIBC_2.34 requirement. crt1.o
 * shipped by glibc >= 2.34 references the new version, which machines
 * running older glibc cannot resolve; the 2.2.5 version is exported by
 * every glibc release.
 *
 * The init callback (nvtop_call_constructors, rcx - 4th argument) drives
 * ELF constructor execution on glibc releases older than 2.34 - with
 * -nostartfiles the platform's __libc_csu_init is absent, and NULL there
 * silently skips every constructor. The fini callback (r8) mirrors it.
 */

	.text
	.globl	_start
	.type	_start, @function
_start:
	endbr64
	xor	%ebp, %ebp
	mov	%rdx, %r9
	pop	%rsi
	mov	%rsp, %rdx
	and	$-16, %rsp
	push	%rax
	push	%rsp
	leaq	nvtop_call_constructors(%rip), %rcx  /* init callback, 4th arg */
	leaq	nvtop_program_fini(%rip), %r8       /* fini callback, 5th arg */
	mov	main@GOTPCREL(%rip), %rdi
	call	*__libc_start_main@GOTPCREL(%rip)
	hlt
	.size	_start, .-_start

	.symver __libc_start_main, __libc_start_main@GLIBC_2.2.5
