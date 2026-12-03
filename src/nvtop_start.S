/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Custom process entry point: binds __libc_start_main to its GLIBC_2.2.5
 * symbol version so the binary carries no GLIBC_2.34 requirement. crt1.o
 * shipped by glibc >= 2.34 references the new version, which machines
 * running older glibc cannot resolve; the 2.2.5 version is exported by
 * every glibc release. The sequence mirrors the x86-64 crt1.o prologue,
 * with -no-pie so main resolves directly.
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
	xor	%r8d, %r8d
	xor	%ecx, %ecx
	mov	main@GOTPCREL(%rip), %rdi
	call	*__libc_start_main@GOTPCREL(%rip)
	hlt
	.size	_start, .-_start

	.symver __libc_start_main, __libc_start_main@GLIBC_2.2.5
