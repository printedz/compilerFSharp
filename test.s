    .text
    .globl _main
_main:
    pushq %rbp
    movq %rsp, %rbp
    subq $48, %rsp
    movl $2, -4(%rbp)
    cmpl $1, -4(%rbp)
    movl $0, -8(%rbp)
    setg %al
    movzbl %al, %r10d
    movl %r10d, -8(%rbp)
    cmpl $0, -8(%rbp)
    je .LL0
    movl $1, -12(%rbp)
    notl -12(%rbp)
    movl $0, -16(%rbp)
    movl -12(%rbp), %r10d
    addl %r10d, -16(%rbp)
    movl $3, -20(%rbp)
    negl -20(%rbp)
    movl -16(%rbp), %r10d
    movl %r10d, -24(%rbp)
    movl -20(%rbp), %r10d
    addl %r10d, -24(%rbp)
    movl $5, %eax
    cdq
    movl $2, %r10d
    idivl %r10d
    movl %edx, -28(%rbp)
    movl -28(%rbp), %r10d
    movl %r10d, -32(%rbp)
    movl -32(%rbp), %r10d
    movl $2, %eax
    imull %eax, %r10d
    movl %r10d, -32(%rbp)
    movl -24(%rbp), %r10d
    movl %r10d, -36(%rbp)
    movl -32(%rbp), %r10d
    addl %r10d, -36(%rbp)
    movl -36(%rbp), %eax
    movq %rbp, %rsp
    popq %rbp
    ret
    jmp .LL1
.LL0:
    movl $1, -40(%rbp)
    negl -40(%rbp)
    movl -40(%rbp), %eax
    movq %rbp, %rsp
    popq %rbp
    ret
.LL1:
    movl $0, %eax
    movq %rbp, %rsp
    popq %rbp
    ret
