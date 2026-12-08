; IDLEHLT: for MS-DOS before POWER.EXE is generally available
; You don't need this on FREEDOS; instead add IDLEHLT=1

CPU 8086

ORG 0

	dd	0FFFFh
	dw	8000h
	dw	strategy
i	dw	interrupt_start
	db	'IDLEHLT$'
request	dd	0

int28entry:
	sti
	hlt
	cli
	jmp	0000:0000

strategy:
	mov	[cs:request], bx
	mov	[cs:request + 2], es
	retf

interrupt:
	push	ds
	push	bx
	lds	bx, [cs:request]
	mov	[bx + 3], word 8103h
.exit	pop	bx
	pop	ds
	retf

interrupt_start:
	push	ds
	push	bx
	push	ax
	push	es
	push	dx
	push	cs
	pop	ds
	mov	[i], word interrupt
	mov	ax, 3528h
	int	21h
	mov	[int28entry + 4], bx
	mov	[int28entry + 6], es
	mov	dx, int28entry
	push	cs
	pop	ds
	mov	ax, 2528h
	int	21h
	lds	bx, [cs:request]
	mov	[bx + 0Eh], word interrupt_start
	mov	[bx + 10h], cs
	mov	[bx + 3], word 0100h
	pop	dx
	pop	es
	pop	ax
	jmp	interrupt.exit
