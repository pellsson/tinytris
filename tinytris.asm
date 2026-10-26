;
; tinytris - Tetris in 168 bytes (171 with game over)
;
; ## Registers ##
;
; bx = board top (0xFFFE)
; cl = piece-x (bits 0-4) | gravity counter (bits 5-7)
; ch = always zero
; si = piece row ptr into board
; dx = piece mask
; di = zero, collision result after piece_op
; es = 0xb800
;
; ax, bp = clobber
;
; ## Entry state (DOS .COM) ##
;
; cs=ds=es=ss, sp=di=0xFFFE, ch=0, 80x25 text mode
;
; ## Defines (nasm -D...) ##
;
; WITH_GAMEOVER     freeze when a piece lands on the top row (+3 bytes)
; WITH_STRICT       do not trust di from the .COM loader (+2 bytes)
; WITH_BOOT_SECTOR  512 byte boot sector instead of a .COM (implies WITH_STRICT)
;
bits 16
%ifdef WITH_BOOT_SECTOR
%define WITH_STRICT
org 0x3c00                                      ; 0400:3c00 = 7c00
%else
org 0x100
%endif

start:
%ifdef WITH_BOOT_SECTOR
	jmp 0x0400:.seg         ; seg 0400: board at 4000..402E, clear of the IVT and the code
.seg:
	push cs
	pop ds
	push cs
	pop es
	push cs
	pop ss
	mov sp, -2
	xor cx, cx
%endif
	mov bx, sp              ; board: 24 rows at FFFE,0000..002C, floor at 002E
%ifdef WITH_STRICT
	mov di, sp              ; rep stosw below needs di = sp
%endif
	mov ax, 0x8018          ; walls: bit 15 left, bits 4,3 right; cells 14..5
	mov cl, 24
	rep stosw               ; di = sp at entry
	mov [di], bx            ; floor = 0xFFFE, sorts above a full row (0xFFF8)
	push 0xb800
	pop es
spawn:
	in al, 0x40             ; PIT counter = random
	aam 7
	cbw
	cwd
	xchg ax, si
	mov dl, [si+pieces]     ; a byte of the key handler's code (see below)
%ifndef WITH_GAMEOVER
	add dl, 0x4E            ; undo the table transform
%endif
	mov cl, 7
	mov si, bx
redraw:
	mov sp, bx              ; drop whatever the key handler left on the stack
	xor di, di
	call piece_toggle       ; piece on
	pusha
	mov cl, 25              ; ch is always 0
.row:
	mov dx, [bx]
.col:
	shl dx, 1               ; CF = next cell, ZF = row done (wall bits give 13 cells)
	salc                    ; al = CF ? 0xFF : 0, no flags touched
	cbw                     ; ax = 0xFFFF or 0
	stosw
	stosw
	jnz .col
	add di, 160 - 13*4
	inc bx
	inc bx
	loop .row
	popa
	call piece_toggle       ; piece off
	mov ah, 1
	int 0x16
	jz gravity
	pusha                   ; try the move live, popa takes it back
	cbw                     ; ah = 0 (al = ascii of the waiting key)
	int 0x16
	aam 3                   ; any key -> 0..2: j rotate, k left, l right
	cbw
	dec ax                  ; 0 rotate, +1 left, -1 right
	jnz .move
	mov bp, 16              ; not mov bp,bx: once dx is 0 the extra turns bleed bits
.r:
	shr dx, 1
	rcr ax, 13              ; 17-bit rotate: bit p -> (13(p+1)-1) mod 17 = 90 degrees
	dec bp
	jnz .r
	xchg ax, dx             ; ax = 0
.move:
	add cx, ax              ; 01 C1
;
; ## Piece table ##
;
; The 7 piece bytes are the code bytes starting at the C1 above:
;
;   01 [C1]        add cx, ax
;   [15 18 F9]     adc ax, 0xF918  (filler, ax and flags are dead here)
;   [E8 26 00]     call piece_test (displacement must stay 0x0026)
;
;   byte    C1 15 18 F9 E8 26 00
;   +0x4E   0F 63 66 47 36 74 4E
;   piece    I  S  O  L  Z  J  T
;
; WITH_GAMEOVER puts a js $ before piece_test, which moves the call
; displacement, so that build uses a plain table instead (+3 bytes).
;
%ifndef WITH_GAMEOVER
pieces equ $ - 1
	db 0x15, 0x18, 0xF9     ; adc ax, 0xF918
%endif
	call piece_test
	jz gravity              ; accepted: mov sp,bx drops the pusha copy
	popa                    ; rejected
gravity:
	add cl, 32              ; counter lives above the 5 shift bits of cl
	jnc redraw
	lodsw                   ; one row down
	call piece_test
	jz redraw               ; free: keep falling
	dec si                  ; blocked: back up one row and land
	dec si
%ifdef WITH_GAMEOVER
	js $                    ; landed on the top row: game over
%endif
	call piece_toggle       ; stamp the piece, fall into the line check

remove_lines:
.next:
	cmp word [si], byte -8  ; 0xFFF8 = full row, the floor sorts above it
	ja spawn                ; si = top row of the landed piece, nothing above can be full
	jnz .next_row
.more:
	mov ax, [si-2]          ; full row: pull every row above down one
	mov [si], ax
	dec si
	dec si
	jns .more               ; only the top row has a negative address
.next_row:
	lodsw
	jmp .next

piece_test:
	mov al, 0x23            ; and [si], ax
	db 0x3D                 ; cmp ax, imm16: swallows the next two bytes
piece_toggle:
	mov al, 0x31            ; xor [si], ax
piece_op:
	mov byte [.mode], al
	pusha
.nib:
	mov ax, dx
	and ax, 0x0f
	shl ax, cl
.mode:
	and word [si], ax       ; opcode patched above
	or di, ax
	lodsw
	shr dx, 4
	jnz .nib
	or di, di
	popa
	ret

%ifdef WITH_GAMEOVER
pieces:
	db 0x0F, 0x47, 0x2E, 0x63, 0x36, 0x33, 0x27   ; I L J S Z O T
%endif

%ifdef WITH_BOOT_SECTOR
	times 510 - ($ - $$) db 0
	dw 0xAA55
%endif
