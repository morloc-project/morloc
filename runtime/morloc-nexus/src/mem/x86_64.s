# Made by regenerate.py from LLVM libc, commit 6dfe1677ab8dffbc6ec13d53a1e0215d75147689.
# Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
# See LICENSE.TXT. SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

    .pushsection .text.morloc_mem,"ax",@progbits

    .globl morloc_memcpy
    .hidden morloc_memcpy
    .type morloc_memcpy,@function
    .section .text.morloc_mem,"ax",@progbits
    .p2align 4
morloc_memcpy:
    .cfi_startproc
    movq %rdi, %rax
    cmpq $4, %rdx
    ja .Lmorloc_memcpy_BB0_6
    leaq .Lmorloc_memcpy_JTI0_0(%rip), %rcx
    movslq (%rcx,%rdx,4), %rdx
    addq %rcx, %rdx
    jmpq *%rdx
.Lmorloc_memcpy_BB0_24:
    retq
.Lmorloc_memcpy_BB0_5:
    movl (%rsi), %ecx
    movl %ecx, (%rax)
    retq
.Lmorloc_memcpy_BB0_3:
    movzbl 2(%rsi), %ecx
    movb %cl, 2(%rax)
.Lmorloc_memcpy_BB0_4:
    movzwl (%rsi), %ecx
    movw %cx, (%rax)
    retq
.Lmorloc_memcpy_BB0_2:
    movzbl (%rsi), %ecx
    movb %cl, (%rax)
    retq
.Lmorloc_memcpy_BB0_6:
    cmpq $7, %rdx
    ja .Lmorloc_memcpy_BB0_8
    movl (%rsi), %ecx
    movl %ecx, (%rax)
    movl -4(%rsi,%rdx), %ecx
    movl %ecx, -4(%rax,%rdx)
    retq
.Lmorloc_memcpy_BB0_8:
    cmpq $15, %rdx
    ja .Lmorloc_memcpy_BB0_10
    movq (%rsi), %rcx
    movq %rcx, (%rax)
    movq -8(%rsi,%rdx), %rcx
    movq %rcx, -8(%rax,%rdx)
    retq
.Lmorloc_memcpy_BB0_10:
    cmpq $32, %rdx
    ja .Lmorloc_memcpy_BB0_12
    movups (%rsi), %xmm0
    movups %xmm0, (%rax)
    movups -16(%rsi,%rdx), %xmm0
    movups %xmm0, -16(%rax,%rdx)
    retq
.Lmorloc_memcpy_BB0_12:
    cmpq $64, %rdx
    ja .Lmorloc_memcpy_BB0_14
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movups %xmm1, 16(%rax)
    movups %xmm0, (%rax)
    movups -32(%rsi,%rdx), %xmm0
    movups -16(%rsi,%rdx), %xmm1
    movups %xmm1, -16(%rax,%rdx)
    movups %xmm0, -32(%rax,%rdx)
    retq
.Lmorloc_memcpy_BB0_14:
    cmpq $128, %rdx
    ja .Lmorloc_memcpy_BB0_16
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movups 32(%rsi), %xmm2
    movups 48(%rsi), %xmm3
    movups %xmm3, 48(%rax)
    movups %xmm2, 32(%rax)
    movups %xmm1, 16(%rax)
    movups %xmm0, (%rax)
    movups -64(%rsi,%rdx), %xmm0
    movups -48(%rsi,%rdx), %xmm1
    movups -32(%rsi,%rdx), %xmm2
    movups -16(%rsi,%rdx), %xmm3
    movups %xmm3, -16(%rax,%rdx)
    movups %xmm2, -32(%rax,%rdx)
    movups %xmm1, -48(%rax,%rdx)
    movups %xmm0, -64(%rax,%rdx)
    retq
.Lmorloc_memcpy_BB0_16:
    pushq %r14
    .cfi_def_cfa_offset 16
    pushq %rbx
    .cfi_def_cfa_offset 24
    .cfi_offset %rbx, -24
    .cfi_offset %r14, -16
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movups %xmm1, 16(%rax)
    movups %xmm0, (%rax)
    movl %eax, %r9d
    andl $31, %r9d
    movl $32, %r8d
    subq %r9, %r8
    leaq (%rax,%r8), %rcx
    leaq (%rsi,%r8), %rdi
    leaq (%rdx,%r9), %r11
    addq $-65, %r11
    subq %r8, %rdx
    addq $-32, %rdx
    movq %r11, %r10
    shrq $5, %r10
    incq %r10
    movl %r10d, %r8d
    andl $7, %r8d
    cmpq $224, %r11
    jae .Lmorloc_memcpy_BB0_18
    xorl %r11d, %r11d
    jmp .Lmorloc_memcpy_BB0_21
.Lmorloc_memcpy_BB0_18:
    andq $-8, %r10
    movq %rax, %rbx
    subq %r9, %rbx
    movq %rsi, %r14
    subq %r9, %r14
    xorl %r11d, %r11d
.Lmorloc_memcpy_BB0_19:
    movups 32(%r14,%r11), %xmm0
    movups 48(%r14,%r11), %xmm1
    movaps %xmm1, 48(%rbx,%r11)
    movaps %xmm0, 32(%rbx,%r11)
    movups 64(%r14,%r11), %xmm0
    movups 80(%r14,%r11), %xmm1
    movaps %xmm1, 80(%rbx,%r11)
    movaps %xmm0, 64(%rbx,%r11)
    movups 96(%r14,%r11), %xmm0
    movups 112(%r14,%r11), %xmm1
    movaps %xmm1, 112(%rbx,%r11)
    movaps %xmm0, 96(%rbx,%r11)
    movups 128(%r14,%r11), %xmm0
    movups 144(%r14,%r11), %xmm1
    movaps %xmm1, 144(%rbx,%r11)
    movaps %xmm0, 128(%rbx,%r11)
    movups 160(%r14,%r11), %xmm0
    movups 176(%r14,%r11), %xmm1
    movaps %xmm1, 176(%rbx,%r11)
    movaps %xmm0, 160(%rbx,%r11)
    movups 192(%r14,%r11), %xmm0
    movups 208(%r14,%r11), %xmm1
    movaps %xmm0, 192(%rbx,%r11)
    movaps %xmm1, 208(%rbx,%r11)
    movups 224(%r14,%r11), %xmm0
    movups 240(%r14,%r11), %xmm1
    movaps %xmm0, 224(%rbx,%r11)
    movaps %xmm1, 240(%rbx,%r11)
    movups 256(%r14,%r11), %xmm0
    movups 272(%r14,%r11), %xmm1
    movaps %xmm1, 272(%rbx,%r11)
    movaps %xmm0, 256(%rbx,%r11)
    addq $256, %r11
    addq $-8, %r10
    jne .Lmorloc_memcpy_BB0_19
    testq %r8, %r8
    je .Lmorloc_memcpy_BB0_23
.Lmorloc_memcpy_BB0_21:
    subq %r9, %r11
    addq %r11, %rsi
    addq $32, %rsi
    leaq (%rax,%r11), %r9
    addq $32, %r9
.Lmorloc_memcpy_BB0_22:
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movaps %xmm1, 16(%r9)
    movaps %xmm0, (%r9)
    addq $32, %rsi
    addq $32, %r9
    decq %r8
    jne .Lmorloc_memcpy_BB0_22
.Lmorloc_memcpy_BB0_23:
    movups (%rdi,%rdx), %xmm0
    movups 16(%rdi,%rdx), %xmm1
    movups %xmm1, 16(%rcx,%rdx)
    movups %xmm0, (%rcx,%rdx)
    popq %rbx
    .cfi_def_cfa_offset 16
    popq %r14
    .cfi_def_cfa_offset 8
    .cfi_restore %rbx
    .cfi_restore %r14
    retq
.Lmorloc_memcpy_func_end0:
    .cfi_endproc
    .section .rodata.morloc_mem,"a",@progbits
    .p2align 2, 0x0
.Lmorloc_memcpy_JTI0_0:
    .long .Lmorloc_memcpy_BB0_24-.Lmorloc_memcpy_JTI0_0
    .long .Lmorloc_memcpy_BB0_2-.Lmorloc_memcpy_JTI0_0
    .long .Lmorloc_memcpy_BB0_4-.Lmorloc_memcpy_JTI0_0
    .long .Lmorloc_memcpy_BB0_3-.Lmorloc_memcpy_JTI0_0
    .long .Lmorloc_memcpy_BB0_5-.Lmorloc_memcpy_JTI0_0
    _ZN18__llvm_libc_morloc6memcpyEPvPKvm = memcpy
    .section .text.morloc_mem,"ax",@progbits
    .size morloc_memcpy, .Lmorloc_memcpy_func_end0-morloc_memcpy

    .globl morloc_memmove
    .hidden morloc_memmove
    .type morloc_memmove,@function
    .section .text.morloc_mem,"ax",@progbits
    .p2align 4
morloc_memmove:
    .cfi_startproc
    movq %rdi, %rax
    cmpq $4, %rdx
    ja .Lmorloc_memmove_BB0_6
    leaq .Lmorloc_memmove_JTI0_0(%rip), %rcx
    movslq (%rcx,%rdx,4), %rdx
    addq %rcx, %rdx
    jmpq *%rdx
.Lmorloc_memmove_BB0_28:
    retq
.Lmorloc_memmove_BB0_5:
    movl (%rsi), %ecx
    movl %ecx, (%rax)
    retq
.Lmorloc_memmove_BB0_3:
    movzwl (%rsi), %ecx
    movw %cx, (%rax)
    retq
.Lmorloc_memmove_BB0_4:
    movzwl (%rsi), %ecx
    movzbl 2(%rsi), %edx
    movw %cx, (%rax)
    movb %dl, 2(%rax)
    retq
.Lmorloc_memmove_BB0_2:
    movzbl (%rsi), %ecx
    movb %cl, (%rax)
    retq
.Lmorloc_memmove_BB0_6:
    cmpq $7, %rdx
    ja .Lmorloc_memmove_BB0_8
    movl (%rsi), %ecx
    movl -4(%rsi,%rdx), %esi
    movl %ecx, (%rax)
    movl %esi, -4(%rax,%rdx)
    retq
.Lmorloc_memmove_BB0_8:
    cmpq $15, %rdx
    ja .Lmorloc_memmove_BB0_10
    movq (%rsi), %rcx
    movq -8(%rsi,%rdx), %rsi
    movq %rcx, (%rax)
    movq %rsi, -8(%rax,%rdx)
    retq
.Lmorloc_memmove_BB0_10:
    cmpq $32, %rdx
    ja .Lmorloc_memmove_BB0_12
    movups (%rsi), %xmm0
    movups -16(%rsi,%rdx), %xmm1
    movups %xmm0, (%rax)
    movups %xmm1, -16(%rax,%rdx)
    retq
.Lmorloc_memmove_BB0_12:
    cmpq $64, %rdx
    ja .Lmorloc_memmove_BB0_14
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movups -32(%rsi,%rdx), %xmm2
    movups -16(%rsi,%rdx), %xmm3
    movups %xmm0, (%rax)
    movups %xmm1, 16(%rax)
    movups %xmm2, -32(%rax,%rdx)
    movups %xmm3, -16(%rax,%rdx)
    retq
.Lmorloc_memmove_BB0_14:
    cmpq $128, %rdx
    ja .Lmorloc_memmove_BB0_16
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movups 32(%rsi), %xmm2
    movups 48(%rsi), %xmm3
    movups -64(%rsi,%rdx), %xmm4
    movups -48(%rsi,%rdx), %xmm5
    movups -32(%rsi,%rdx), %xmm6
    movups -16(%rsi,%rdx), %xmm7
    movups %xmm0, (%rax)
    movups %xmm1, 16(%rax)
    movups %xmm2, 32(%rax)
    movups %xmm3, 48(%rax)
    movups %xmm4, -64(%rax,%rdx)
    movups %xmm5, -48(%rax,%rdx)
    movups %xmm6, -32(%rax,%rdx)
    movups %xmm7, -16(%rax,%rdx)
    retq
.Lmorloc_memmove_BB0_16:
    movq %rax, %rcx
    subq %rsi, %rcx
    movq %rcx, %rdi
    negq %rdi
    cmovsq %rcx, %rdi
    cmpq %rdi, %rdx
    jbe .Lmorloc_memmove_BB0_17
    cmpq %rsi, %rax
    jae .Lmorloc_memmove_BB0_24
    movl %esi, %r8d
    andl $31, %r8d
    movl $32, %edi
    subq %r8, %rdi
    leaq (%rsi,%rdi), %r9
    subq %rdi, %rdx
    leaq (%rax,%rdi), %rcx
    addq $32, %rcx
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movaps (%rsi,%rdi), %xmm2
    movaps 16(%rsi,%rdi), %xmm3
    movups %xmm0, (%rax)
    movups %xmm1, 16(%rax)
    movups %xmm2, (%rax,%rdi)
    movups %xmm3, 16(%rax,%rdi)
    leaq -96(%rdx), %rdi
    movups -64(%rdx,%r9), %xmm3
    movups -48(%rdx,%r9), %xmm0
    movups -32(%rdx,%r9), %xmm1
    movups -16(%rdx,%r9), %xmm2
    movl $112, %edx
    subq %r8, %rdx
    addq %rdx, %rsi
    addq %rax, %rdx
    xorl %r8d, %r8d
.Lmorloc_memmove_BB0_22:
    movaps -48(%rsi,%r8), %xmm4
    movaps -32(%rsi,%r8), %xmm5
    movaps -16(%rsi,%r8), %xmm6
    movaps (%rsi,%r8), %xmm7
    movups %xmm4, -48(%rdx,%r8)
    movups %xmm5, -32(%rdx,%r8)
    movups %xmm6, -16(%rdx,%r8)
    movups %xmm7, (%rdx,%r8)
    addq $64, %r8
    cmpq %rdi, %r8
    jb .Lmorloc_memmove_BB0_22
    leaq (%rcx,%rdi), %rdx
    movups %xmm3, (%rcx,%rdi)
    jmp .Lmorloc_memmove_BB0_27
.Lmorloc_memmove_BB0_17:
    movups (%rsi), %xmm0
    movups 16(%rsi), %xmm1
    movups %xmm1, 16(%rax)
    movups %xmm0, (%rax)
    movl %eax, %ecx
    andl $31, %ecx
    movl $32, %edi
    subq %rcx, %rdi
    negq %rcx
    addq %rax, %rcx
    addq $32, %rcx
    addq %rdi, %rsi
    subq %rdi, %rdx
    addq $-32, %rdx
    xorl %edi, %edi
.Lmorloc_memmove_BB0_18:
    movups (%rsi,%rdi), %xmm0
    movups 16(%rsi,%rdi), %xmm1
    movaps %xmm1, 16(%rcx,%rdi)
    movaps %xmm0, (%rcx,%rdi)
    addq $32, %rdi
    cmpq %rdx, %rdi
    jb .Lmorloc_memmove_BB0_18
    movups (%rsi,%rdx), %xmm0
    movups 16(%rsi,%rdx), %xmm1
    movups %xmm1, 16(%rcx,%rdx)
    movups %xmm0, (%rcx,%rdx)
    retq
.Lmorloc_memmove_BB0_24:
    leaq (%rax,%rdx), %rcx
    leaq (%rsi,%rdx), %rdi
    movl %edi, %r8d
    andl $31, %r8d
    movl $32, %r9d
    subq %r8, %r9
    leaq (%rdi,%r9), %r10
    movaps -64(%r9,%rdi), %xmm0
    movaps -48(%r9,%rdi), %xmm1
    orq $-32, %rdi
    leaq (%rcx,%r9), %r11
    movups -64(%r8,%r10), %xmm2
    movups -48(%r8,%r10), %xmm3
    movups %xmm0, -64(%r9,%rcx)
    movups %xmm1, -48(%r9,%rcx)
    movups %xmm2, -64(%r8,%r11)
    movups %xmm3, -48(%r8,%r11)
    movups (%rsi), %xmm3
    movups 16(%rsi), %xmm0
    movups 32(%rsi), %xmm1
    movups 48(%rsi), %xmm2
    negq %rdi
    leaq (%rdx,%rdi), %rcx
    addq $-128, %rcx
.Lmorloc_memmove_BB0_25:
    movups (%rsi,%rcx), %xmm4
    movups 16(%rsi,%rcx), %xmm5
    movups 32(%rsi,%rcx), %xmm6
    movups 48(%rsi,%rcx), %xmm7
    movups %xmm4, (%rax,%rcx)
    movups %xmm5, 16(%rax,%rcx)
    movups %xmm6, 32(%rax,%rcx)
    movups %xmm7, 48(%rax,%rcx)
    addq $-64, %rcx
    jns .Lmorloc_memmove_BB0_25
    movups %xmm3, (%rax)
    movq %rax, %rdx
.Lmorloc_memmove_BB0_27:
    movups %xmm0, 16(%rdx)
    movups %xmm1, 32(%rdx)
    movups %xmm2, 48(%rdx)
    retq
.Lmorloc_memmove_func_end0:
    .cfi_endproc
    .section .rodata.morloc_mem,"a",@progbits
    .p2align 2, 0x0
.Lmorloc_memmove_JTI0_0:
    .long .Lmorloc_memmove_BB0_28-.Lmorloc_memmove_JTI0_0
    .long .Lmorloc_memmove_BB0_2-.Lmorloc_memmove_JTI0_0
    .long .Lmorloc_memmove_BB0_3-.Lmorloc_memmove_JTI0_0
    .long .Lmorloc_memmove_BB0_4-.Lmorloc_memmove_JTI0_0
    .long .Lmorloc_memmove_BB0_5-.Lmorloc_memmove_JTI0_0
    _ZN18__llvm_libc_morloc7memmoveEPvPKvm = memmove
    .section .text.morloc_mem,"ax",@progbits
    .size morloc_memmove, .Lmorloc_memmove_func_end0-morloc_memmove

    .globl morloc_memcmp
    .hidden morloc_memcmp
    .type morloc_memcmp,@function
    .section .text.morloc_mem,"ax",@progbits
    .p2align 4
morloc_memcmp:
    .cfi_startproc
    xorl %eax, %eax
    cmpq $8, %rdx
    ja .Lmorloc_memcmp_BB0_19
    leaq .Lmorloc_memcmp_JTI0_0(%rip), %rcx
    movslq (%rcx,%rdx,4), %rdx
    addq %rcx, %rdx
    jmpq *%rdx
.Lmorloc_memcmp_BB0_2:
    movzbl (%rdi), %eax
    movzbl (%rsi), %ecx
    subl %ecx, %eax
    retq
.Lmorloc_memcmp_BB0_3:
    movl (%rdi), %eax
    bswapl %eax
    movl (%rsi), %ecx
    jmp .Lmorloc_memcmp_BB0_9
.Lmorloc_memcmp_BB0_4:
    movzwl (%rdi), %eax
    rolw $8, %ax
    movzwl %ax, %eax
    movzwl (%rsi), %ecx
    jmp .Lmorloc_memcmp_BB0_14
.Lmorloc_memcmp_BB0_5:
    movzwl (%rdi), %eax
    rolw $8, %ax
    movzwl %ax, %eax
    movzwl (%rsi), %ecx
    rolw $8, %cx
    movzwl %cx, %ecx
    subl %ecx, %eax
    jne .Lmorloc_memcmp_BB0_6
    movzbl 2(%rdi), %eax
    movzbl 2(%rsi), %ecx
    subl %ecx, %eax
    retq
.Lmorloc_memcmp_BB0_7:
    movl (%rdi), %eax
    bswapl %eax
    movl (%rsi), %ecx
    bswapl %ecx
    subq %rcx, %rax
    movzwl %ax, %ecx
    shrq %rax
    orl %ecx, %eax
    jne .Lmorloc_memcmp_BB0_6
    movl 3(%rdi), %eax
    bswapl %eax
    movl 3(%rsi), %ecx
.Lmorloc_memcmp_BB0_9:
    bswapl %ecx
    subq %rcx, %rax
    movzwl %ax, %ecx
    shrq %rax
    orl %ecx, %eax
    retq
.Lmorloc_memcmp_BB0_10:
    movl (%rdi), %eax
    bswapl %eax
    movl (%rsi), %ecx
    bswapl %ecx
    subq %rcx, %rax
    movzwl %ax, %ecx
    shrq %rax
    orl %ecx, %eax
    jne .Lmorloc_memcmp_BB0_6
    movzbl 4(%rdi), %eax
    movzbl 4(%rsi), %ecx
    subl %ecx, %eax
    retq
.Lmorloc_memcmp_BB0_12:
    movl (%rdi), %eax
    bswapl %eax
    movl (%rsi), %ecx
    bswapl %ecx
    subq %rcx, %rax
    movzwl %ax, %ecx
    shrq %rax
    orl %ecx, %eax
    jne .Lmorloc_memcmp_BB0_6
    movzwl 4(%rdi), %eax
    rolw $8, %ax
    movzwl %ax, %eax
    movzwl 4(%rsi), %ecx
.Lmorloc_memcmp_BB0_14:
    rolw $8, %cx
    movzwl %cx, %ecx
    subl %ecx, %eax
    retq
.Lmorloc_memcmp_BB0_16:
    movq (%rdi), %rcx
    movq (%rsi), %rdx
.Lmorloc_memcmp_BB0_17:
    cmpq %rdx, %rcx
    jne .Lmorloc_memcmp_BB0_18
.Lmorloc_memcmp_BB0_6:
    retq
.Lmorloc_memcmp_BB0_19:
    cmpq $16, %rdx
    ja .Lmorloc_memcmp_BB0_22
    movq (%rdi), %rcx
    movq (%rsi), %r8
    cmpq %r8, %rcx
    jne .Lmorloc_memcmp_BB0_29
    movq -8(%rdi,%rdx), %rcx
    movq -8(%rsi,%rdx), %rdx
    jmp .Lmorloc_memcmp_BB0_17
.Lmorloc_memcmp_BB0_18:
    bswapq %rcx
    bswapq %rdx
    cmpq %rdx, %rcx
    jmp .Lmorloc_memcmp_BB0_30
.Lmorloc_memcmp_BB0_22:
    movl %edi, %eax
    andl $7, %eax
    cmpq $384, %rdx
    setb %cl
    testq %rax, %rax
    sete %r8b
    orb %cl, %r8b
    jne .Lmorloc_memcmp_BB0_25
    movq (%rdi), %rcx
    movq (%rsi), %r8
    cmpq %r8, %rcx
    jne .Lmorloc_memcmp_BB0_29
    movl $8, %ecx
    subq %rax, %rcx
    addq %rcx, %rdi
    addq %rcx, %rsi
    subq %rcx, %rdx
.Lmorloc_memcmp_BB0_25:
    addq $-8, %rdx
    xorl %eax, %eax
    .p2align 4
.Lmorloc_memcmp_BB0_26:
    movq (%rdi,%rax), %rcx
    movq (%rsi,%rax), %r8
    cmpq %r8, %rcx
    jne .Lmorloc_memcmp_BB0_29
    addq $8, %rax
    cmpq %rdx, %rax
    jb .Lmorloc_memcmp_BB0_26
    movq (%rdi,%rdx), %rcx
    movq (%rsi,%rdx), %rdx
    xorl %eax, %eax
    jmp .Lmorloc_memcmp_BB0_17
.Lmorloc_memcmp_BB0_29:
    bswapq %rcx
    bswapq %r8
    cmpq %r8, %rcx
.Lmorloc_memcmp_BB0_30:
    movl $-5, %ecx
    movl $5, %eax
    cmovbl %ecx, %eax
    retq
.Lmorloc_memcmp_func_end0:
    .cfi_endproc
    .section .rodata.morloc_mem,"a",@progbits
    .p2align 2, 0x0
.Lmorloc_memcmp_JTI0_0:
    .long .Lmorloc_memcmp_BB0_6-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_2-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_4-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_5-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_3-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_10-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_12-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_7-.Lmorloc_memcmp_JTI0_0
    .long .Lmorloc_memcmp_BB0_16-.Lmorloc_memcmp_JTI0_0
    _ZN18__llvm_libc_morloc6memcmpEPKvS1_m = memcmp
    .section .text.morloc_mem,"ax",@progbits
    .size morloc_memcmp, .Lmorloc_memcmp_func_end0-morloc_memcmp

    .popsection
