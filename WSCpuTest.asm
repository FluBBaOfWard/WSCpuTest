;-----------------------------------------------------------------------------
;
;  WonderSwan CPU Test
;         by Fredrik Ahlström, 2022-2024
;         https://github.com/FluBBaOfWard/WSCpuTest
;
;  UP/DOWN    - Choose option
;  A          - Start
;
;  Assemble with: 
;                   nasm -f bin -o WSCpuTest.wsc WSCpuTest.asm
;
;-----------------------------------------------------------------------------

	ORG 0xF0000
	CPU 186
	BITS 16

	%include "WonderSwan.inc"

	MYSEGMENT equ 0xf000
	foregroundMap equ WS_TILE_BANK - MAP_SIZE
	backgroundMap equ foregroundMap - MAP_SIZE
	spriteTable equ backgroundMap - SPR_TABLE_SIZE

	PSR_S equ 0x80
	PSR_Z equ 0x40
	PSR_P equ 0x04

SECTION .text start=0xF0000

initialize:
	cli
	cld

;-----------------------------------------------------------------------------
; Initialize registers and RAM
;-----------------------------------------------------------------------------
	mov ax, MYSEGMENT
	mov ds, ax
	xor ax, ax
	mov es, ax			; Set ES segment to 0x0000 (RAM).

	; Setup stack
	mov bp, ax
	mov ss, ax
	mov sp, WS_STACK

	; Clear Ram
	mov di, 0x0100
	mov cx, 0x1E80
	rep stosw

	out IO_SRAM_BANK,al

;-----------------------------------------------------------------------------
; Initialize variables
;-----------------------------------------------------------------------------
	mov word [es:globalFrameCounter], 0
	mov word [es:lfsr1], 0x0234
	mov word [es:lfsr2], 0x7321
	mov word [es:lfsr3], 0x0001
	mov word [es:lfsr3+2], 0x8420
	in al, SYSTEM_CTRL1
	mov bx, 0xF242
	test al, 2
	jne notMonoMulu
	mov bx, 0xF202
notMonoMulu:
	mov [es:muluFlags], bx

;-----------------------------------------------------------------------------
; Initialize video
;-----------------------------------------------------------------------------
	in al, SYSTEM_CTRL2
;	or al, VMODE_4C | VMODE_CLEANINIT
	or al, VMODE_CLEANINIT
	out SYSTEM_CTRL2, al

	xor ax, ax
	mov al, BG_MAP( backgroundMap ) | FG_MAP( foregroundMap )
	out IO_SCR_AREA, al

	mov al, SPR_AREA( spriteTable )
	out IO_SPR_AREA, al

	in al, IO_LCD_IF_CTRL
	or al, LCD_ON
	out IO_LCD_IF_CTRL, al

	xor al, al
	out IO_LCD_SEG_DATA, al

;-----------------------------------------------------------------------------
; Register our interrupt handlers
;-----------------------------------------------------------------------------
	mov di, 0*4		; Division error vector
	mov word [es:di], divisionErrorHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 1*4		; Trap/Brk
	mov word [es:di], trapHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 2*4		; NMI
	mov word [es:di], nmiHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 3*4		; Int3
	mov word [es:di], int3InstructionHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 4*4		; BRKV
	mov word [es:di], overflowExceptionHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 5*4		; CHKIND
	mov word [es:di], boundsExceptionHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 6*4		; Undefined instruction vector
	mov word [es:di], undefinedInstructionHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 7*4		; POLL
	mov word [es:di], pollExceptionHandler
	mov word [es:di + 2], MYSEGMENT

	mov di, 0x10*4	; output char vector
	mov word [es:di], outputCharHandler
	mov word [es:di + 2], MYSEGMENT

	mov ax, INT_BASE	; 0x20
	out IO_INT_VECTOR, al

	mov di, INTVEC_VBLANK_START
	add di, ax
	shl di, 2
	mov word [es:di], vblankInterruptHandler
	mov word [es:di + 2], MYSEGMENT

	; Clear HBL & Timer
	xor ax, ax
	out IOw_H_BLANK_TIMER, ax
	out IO_TIMER_CTRL, al

	; Acknowledge all interrupts
	dec al
	out INT_CAUSE_CLEAR, al

	; Enable VBL interrupt
	mov al, INT_VBLANK_START 
	out IO_INT_ENABLE, al

	; We have finished initializing, interrupts can now fire again
	sti

;-----------------------------------------------------------------------------
; Copy font tile data into WS's tile mem
;-----------------------------------------------------------------------------
	; Copy font tile data to tile bank 1
	xor ax,ax
	mov si, MonoFont
	mov di, WS_TILE_BANK + 16*16*2
	mov cx, 8*16*6
monoFontLoop:
	lodsb
	stosw
	loop monoFontLoop

;-----------------------------------------------------------------------------
; Copy font palette into WSC's palette area
;-----------------------------------------------------------------------------

	; Copy 2-colour (2 bytes per colour) font palette to 
	; beginning of palettes area (becoming palette 0)
	mov si, FontTilePalette
	mov di, WSC_PALETTES
	mov cx, 2
	rep movsw

	mov ax, 0x7f0
	out IO_LCD_GRAY_01, ax
	mov ax, 0x0010
	out IOw_SCR_LUT_0, ax
	mov ax, 0x0020
	out IOw_SCR_LUT_1, ax

;-----------------------------------------------------------------------------
; Make background map point to our tiles, essentially "painting" the
; background layer with our tiles, coloured as per our palettes
;-----------------------------------------------------------------------------
main:
	call clearScreen

	mov si, headLineStr
	call writeString

	mov si, menuTestAllStr
	call writeString
	mov si, menuTestLogicStr
	call writeString
	mov si, menuTestArithmeticStr
	call writeString
	mov si, menuTestRotShiftStr
	call writeString
	mov si, menuTestMiscStr
	call writeString
	mov si, menuTestMultiplicationStr
	call writeString
	mov si, menuTestDivisionStr
	call writeString
	mov si, menuTestSDivisionStr
	call writeString

	; Turn on display
	mov al, BG_ON
	out IO_DISPLAY_CTRL, al

;-----------------------------------------------------------------------------
;
; BEGIN main area
;
;-----------------------------------------------------------------------------
mainLoop:
	hlt					; Wait until next interrupt

	mov al, KEYPAD_READ_ARROWS_H
	out IO_KEYPAD, al
	nop
	nop
	nop
	nop
	in al, IO_KEYPAD
	mov bl, al
	mov al, KEYPAD_READ_BUTTONS
	out IO_KEYPAD, al
	nop
	nop
	nop
	nop
	in al, IO_KEYPAD
	and al, 0x0F
	shl bl, 4
	or al, bl
	mov bl, [es:keysHeld]
	mov [es:keysHeld], al
	xor bl, al
	and bl, al
	mov [es:keysDown], bl

	; Check player input
;	test al, PAD_RIGHT
;	jnz speed_up

;	test al, PAD_LEFT
;	jnz speed_down

	mov cl, [es:menuYPos]
	test bl, (PAD_UP<<4)
	jz dontMoveUp
	sub cl, 1
	jns dontMoveUp
	mov cl, 0
dontMoveUp:
	test bl, (PAD_DOWN<<4)
	jz dontMoveDown
	add cl, 1
	cmp cl, 7
	js dontMoveDown
	mov cl, 7
dontMoveDown:
	mov [es:menuYPos], cl

	mov ch, cl
	add ch, 1
	mov byte [es:cursorXPos], 0
	mov [es:cursorYPos], ch
	mov al, ' '
	int 0x10
	add ch, 1
	mov byte [es:cursorXPos], 0
	mov [es:cursorYPos], ch
	mov al, '>'
	int 0x10
	add ch, 1
	mov byte [es:cursorXPos], 0
	mov [es:cursorYPos], ch
	mov al, ' '
	int 0x10

	test bl, PAD_A
	jz mainLoop
	call clearScreen

	cmp cl, 0
	jz testAll
	cmp cl, 1
	jz testLogic
	cmp cl, 2
	jz testArithmetic
	cmp cl, 3
	jz testRotShift
	cmp cl, 4
	jz testMisc
	cmp cl, 5
	jz testMultiplication
	cmp cl, 6
	jz testDivision
	cmp cl, 7
	jz testSDivision
	; No input, restart main loop
	jmp mainLoop
;-----------------------------------------------------------------------------
;
; END main area
;
;-----------------------------------------------------------------------------
testAll:
	call runLogic
	call runArithmetic
	call runRotShift
	call runMisc
	call runMultiplication
	call runUDivision
	call runSDivision

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
testLogic:
	call runLogic

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
testArithmetic:
	call runArithmetic

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
testRotShift:
	call runRotShift

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
testMisc:
	call runMisc

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
testMultiplication:
	call runMultiplication

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
testDivision:
	call runUDivision

	call checkKeyInput
	jmp main
;-----------------------------------------------------------------------------
testSDivision:
	call runSDivision

	call checkKeyInput
	jmp main

;-----------------------------------------------------------------------------
runLogic:
	call testEqu
	call testAnd8
;	call testAnd16
	call testNot8
;	call testNot16
	call testOr8
	call testTest8
	call testXor8
	call testInc8
	jmp testDec8
;-----------------------------------------------------------------------------
runArithmetic:
	call testAdd8
	call testSub8
	call testCmp8
	call testNeg8
	call testAdc8
	call testSbb8
	call testAdd16
	call testSub16
	call testAdc16
	jmp testSbb16
;-----------------------------------------------------------------------------
runRotShift:
;	call runShiftRotate
	call testRol8
	call testRor8
	call testRcl8
;	call testRcl16
	call testRcl16Rnd
	call testRcr8
;	call testRcr16
	call testRcr16Rnd
	call testShl8
	call testShr8
	jmp testSar8
;-----------------------------------------------------------------------------
runMisc:
	call testStack
	call testJmp
	call testTrap
	call testBound
	call testDaa
	call testDas
	call testAaa
	call testAas
	jmp testUndefinedOps
;-----------------------------------------------------------------------------
runMultiplication:
	call testMulu8
	call testMuls8
	call testMulu16
	call testMuls16
	call testMulsIm
	call testMulsIm8
	jmp testAad
;-----------------------------------------------------------------------------
runUDivision:
	call testAam
	call testDivu16
	jmp testDivu8
;-----------------------------------------------------------------------------
runSDivision:
	call testDivs16
	jmp testDivs8

;-----------------------------------------------------------------------------
; Test equality by CMP, SUB & XOR of all byte/word values.
;-----------------------------------------------------------------------------
testEqu:
	mov si, testingEquStr
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	mov cl, 0
testEqu8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], cl
	mov al, cl
	cmp al, cl
	jnz equ8Failed
	sub al, cl
	jnz equ8Failed
	mov al, cl
	xor al, cl
	jnz equ8Failed
continueEqu8:
	inc cl
	jnz testEqu8Loop

	mov cl, 0
testNeq8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], cl
	mov al, cl
	inc al
	cmp al, cl
	jz neq8Failed
	sub al, cl
	jz neq8Failed
	mov al, cl
	inc al
	xor al, cl
	jz neq8Failed
continueNeq8:
	inc cl
	jnz testNeq8Loop

	hlt
	mov al, 10
	int 0x10
	mov si, test16x16InputStr
	call writeString
	mov byte [es:isTesting], 3

	mov cx, 0
testEqu16Loop:
	mov [es:inputVal1], cx
	mov [es:inputVal2], cx
	mov ax, cx
	cmp ax, cx
	jnz equ16Failed
	sub ax, cx
	jnz equ16Failed
	mov ax, cx
	xor ax, cx
	jnz equ16Failed
continueEqu16:
	inc cx
	jnz testEqu16Loop

	mov cx, 0
testNeq16Loop:
	mov [es:inputVal1], cx
	mov [es:inputVal2], cx
	mov ax, cx
	inc ax
	cmp ax, cx
	jz neq16Failed
	sub ax, cx
	jz neq16Failed
	mov ax, cx
	inc ax
	xor ax, cx
	jz neq16Failed
continueNeq16:
	inc cx
	jnz testNeq16Loop
	jmp endTestWriteOk

equ8Failed:
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jnz continueEqu8
	ret
neq8Failed:
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jnz continueNeq8
	ret
equ16Failed:
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jnz continueEqu16
	ret
neq16Failed:
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jnz continueNeq16
	ret

;-----------------------------------------------------------------------------
; Test logical AND of all byte values.
;-----------------------------------------------------------------------------
testAnd8:
	mov si, testingAnd8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:expectedResult1], cx
testAnd8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	mov ax, cx
	not ax
	or al, ah
	not al
	mov [es:expectedResult1], al
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or al, 0x02
	mov [es:expectedFlags], ax
	call testAnd8Single
	xor al, 0
	jnz stopAnd8Test
continueAnd8:
	inc cx
	jnz testAnd8Loop
	jmp endTestWriteOk

stopAnd8Test:
	call checkKeyInput
	xor al, 0
	jnz continueAnd8
	ret

;-----------------------------------------------------------------------------
testAnd8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	and al, bl
	pushf

	mov [es:testedResult1], al
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz and8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz and8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	mov cl, [es:inputVal2]
	popf
	and al, cl
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz and8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz and8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

and8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test logical AND of some word values.
;-----------------------------------------------------------------------------
testAnd16:
	mov si, testingAnd16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3

	xor cx, cx
	mov [es:expectedResult1], cx
testAnd16Loop:
	call getLFSR2Value
	mov bx, ax
	call getLFSR1Value
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	not ax
	not bx
	or ax, bx
	not ax
	mov dx, 0xf202
	mov [es:expectedResult1], ax
	or ax, ax			; Test flags
	jns and16notsign
	or dl, 0x80			; Sign
and16notsign:
	or ax, ax			; Test flags
	jnz and16notzero
	or dl, 0x40			; Zero
and16notzero:
	lea bx, PZSTable
	xlat
	and ax, 0x04		; Preserve parity only
	or ax, dx
	mov [es:expectedFlags], ax
	call testAnd16Single
	xor al, 0
	jnz stopAnd16Test
continueAnd16:
	inc cx
	jnz testAnd16Loop
	jmp endTestWriteOk

stopAnd16Test:
	call checkKeyInput
	xor al, 0
	jnz continueAnd16
	ret

;-----------------------------------------------------------------------------
testAnd16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	and ax, bx
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz and16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz and16Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov cx, [es:inputVal2]
	popf
	and ax, cx
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz and16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz and16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

and16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test logical NOT of all byte values.
;-----------------------------------------------------------------------------
testNot8:
	mov si, testingNot8Str
	call writeString
	mov si, test8InputStr
	call writeString

	mov byte [es:isTesting], 4

	xor cx, cx
	mov [es:expectedResult1], cx
	dec ch
testNot8Loop:
	mov [es:inputVal1], cl
	mov [es:expectedResult1], ch
	call testNot8Single
	xor al, 0
	jnz stopNot8Test
continueNot8:
	dec ch
	inc cl
	jnz testNot8Loop
	jmp endTestWriteOk

stopNot8Test:
	call checkKeyInput
	xor al, 0
	jnz continueNot8
	ret

;-----------------------------------------------------------------------------
testNot8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax
	mov ax, 0xF202
	mov [es:expectedFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	popf
	not al
	pushf

	mov [es:testedResult1], al
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz not8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz not8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax
	mov ax, 0xFAD7
	mov [es:expectedFlags], ax

	xor bh, bh
	mov bl, [es:inputVal1]
	popf
	not bl
	pushf

	mov [es:testedResult1], bx
	pop ax
	mov [es:testedFlags], ax
	mov cx, [es:expectedResult1]
	xor bx, cx
	jnz not8Failed
	mov cx, [es:expectedFlags]
	xor ax, cx
	jnz not8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

not8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test logical NOT of all word values.
;-----------------------------------------------------------------------------
testNot16:
	mov si, testingNot16Str
	call writeString
	mov si, test16InputStr
	call writeString

	mov byte [es:isTesting], 5

	xor cx, cx
	xor dx, dx
	dec dx
testNot16Loop:
	mov [es:inputVal1], cx
	mov [es:expectedResult1], dx
	call testNot16Single
	xor al, 0
	jnz stopNot16Test
continueNot16:
	dec dx
	inc cx
	jnz testNot16Loop
	jmp endTestWriteOk

stopNot16Test:
	call checkKeyInput
	xor al, 0
	jnz continueNot16
	ret

;-----------------------------------------------------------------------------
testNot16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax
	mov ax, 0xF202
	mov [es:expectedFlags], ax

	mov ax, [es:inputVal1]
	popf
	not ax
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz not16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz not16Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax
	mov ax, 0xFAD7
	mov [es:expectedFlags], ax

	mov bx, [es:inputVal1]
	popf
	not bx
	pushf

	mov [es:testedResult1], bx
	pop ax
	mov [es:testedFlags], ax
	mov cx, [es:expectedResult1]
	xor bx, cx
	jnz not16Failed
	mov cx, [es:expectedFlags]
	xor ax, cx
	jnz not16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

not16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test logical OR of all byte values.
;-----------------------------------------------------------------------------
testOr8:
	mov si, testingOr8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	mov cx, 0
	mov [es:expectedResult1], cx
testOr8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	mov ax, cx
	not ax
	and al, ah
	not al
	mov [es:expectedResult1], al
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or al, 0x02
	mov [es:expectedFlags], ax
	call testOr8Single
	xor al, 0
	jnz stopOr8Test
continueOr8:
	inc cx
	jnz testOr8Loop
	jmp endTestWriteOk

stopOr8Test:
	call checkKeyInput
	xor al, 0
	jnz continueOr8
	ret

;-----------------------------------------------------------------------------
testOr8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	or al, bl
	pushf

	mov [es:testedResult1], al
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz or8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz or8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	mov cl, [es:inputVal2]
	popf
	or al, cl
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz or8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz or8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

or8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test logical TEST of all byte values.
;-----------------------------------------------------------------------------
testTest8:
	mov si, testingTest8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:expectedResult1], cx
testTest8Loop:
	mov [es:inputVal1], cl
	mov [es:expectedResult1], cl
	mov [es:inputVal2], ch
	mov al, cl
	and al, ch
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or al, 0x02
	mov [es:expectedFlags], ax
	call testTest8Single
	xor al, 0
	jnz stopTest8Test
continueTest8:
	inc cx
	jnz testTest8Loop
	jmp endTestWriteOk

stopTest8Test:
	call checkKeyInput
	xor al, 0
	jnz continueTest8
	ret

;-----------------------------------------------------------------------------
testTest8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	test al, bl
	pushf

	mov [es:testedResult1], al
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz test8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz test8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	xor ah, ah
	mov al, [es:inputVal1]
	mov cl, [es:inputVal2]
	popf
	test al, cl
	pushf

	mov [es:testedResult1], al
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz test8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz test8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

test8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test logical XOR of all byte values.
;-----------------------------------------------------------------------------
testXor8:
	mov si, testingXor8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	mov cx, 0
	mov [es:expectedResult1], cx
testXor8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	mov ax, cx
	and al, ah
	mov bl, cl
	or bl, ch
	not al
	and al, bl
	mov [es:expectedResult1], al
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or al, 0x02
	mov [es:expectedFlags], ax
	call testXor8Single
	cmp al, 0
	jnz stopXor8Test
continueXor8:
	inc cx
	jnz testXor8Loop
	jmp endTestWriteOk

stopXor8Test:
	call checkKeyInput
	cmp al, 0
	jnz continueXor8
	ret

;-----------------------------------------------------------------------------
testXor8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov ah, 0
	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	xor al, bl
	pushf

	mov [es:testedResult1], al
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	cmp ax, cx
	jnz xor8Failed
	mov cx, [es:expectedFlags]
	cmp bx, cx
	jnz xor8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov ah, 0
	mov al, [es:inputVal1]
	mov cl, [es:inputVal2]
	popf
	xor al, cl
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	cmp ax, cx
	jnz xor8Failed
	mov cx, [es:expectedFlags]
	cmp bx, cx
	jnz xor8Failed

	mov ax, 0
	pop cx
	pop bx
	ret

xor8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test INC for all byte values.
;-----------------------------------------------------------------------------
testInc8:
	mov si, testingInc8Str
	call writeString
	mov si, test8InputStr
	call writeString

	mov byte [es:isTesting], 4

	xor cx, cx
testInc8Loop:
	mov [es:inputVal1], cl
	call calcInc8Result
	call testInc8Single
	xor al, 0
	jnz stopInc8Test
continueInc8:
	inc cl
	jnz testInc8Loop
	jmp endTestWriteOk

stopInc8Test:
	call checkKeyInput
	xor al, 0
	jnz continueInc8
	ret

;-----------------------------------------------------------------------------
testInc8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal1]
	popf
	inc bl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz inc8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz inc8Failed

	pushf
	pop bx
	or bx, 0x78FF
	push bx
	mov [es:inputFlags], bx
	xor byte [es:expectedFlags], 0x01

	mov cl, [es:inputVal1]
	popf
	inc cl
	pushf

	mov [es:testedResult1], cl
	pop ax
	mov [es:testedFlags], ax
	mov bl, [es:expectedResult1]
	xor cl, bl
	jnz inc8Failed
	mov bx, [es:expectedFlags]
	xor ax, bx
	jnz inc8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

inc8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcInc8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov al, [es:inputVal1]
	lea bx, IncTable
	xlat
	mov [es:expectedResult1], al
	mov bl, 0x80
	xor bl, al
	jnz inc8NoOv
	xor ch, 0x08
inc8NoOv:
	test al, 0x0F
	jnz inc8NoAC
	or cl, 0x10
inc8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx

	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test DEC for all byte values.
;-----------------------------------------------------------------------------
testDec8:
	mov si, testingDec8Str
	call writeString
	mov si, test8InputStr
	call writeString

	mov byte [es:isTesting], 4

	xor cx, cx
testDec8Loop:
	mov [es:inputVal1], cl
	call calcDec8Result
	call testDec8Single
	xor al, 0
	jnz stopDec8Test
continueDec8:
	inc cl
	jnz testDec8Loop
	jmp endTestWriteOk

stopDec8Test:
	call checkKeyInput
	xor al, 0
	jnz continueDec8
	ret

;-----------------------------------------------------------------------------
testDec8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal1]
	popf
	dec bl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz dec8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz dec8Failed

	pushf
	pop bx
	or bx, 0x78FF
	push bx
	mov [es:inputFlags], bx
	xor byte [es:expectedFlags], 0x01

	mov cl, [es:inputVal1]
	popf
	dec cl
	pushf

	mov [es:testedResult1], cl
	pop ax
	mov [es:testedFlags], ax
	mov bl, [es:expectedResult1]
	xor cl, bl
	jnz dec8Failed
	mov bx, [es:expectedFlags]
	xor ax, bx
	jnz dec8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

dec8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcDec8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov al, [es:inputVal1]
	test al, 0x0F
	jnz dec8NoAC
	or cl, 0x10
dec8NoAC:
	lea bx, DecTable
	xlat
	mov [es:expectedResult1], al
	mov bl, 0x7F
	xor bl, al
	jnz dec8NoOv
	xor ch, 0x08
dec8NoOv:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx

	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ADD for all bytes & bytes values.
;-----------------------------------------------------------------------------
testAdd8:
	mov si, testingAdd8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:expectedResult1], cx
testAdd8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcAdd8Result
	call testAdd8Single
	xor al, 0
	jnz stopAdd8Test
continueAdd8:
	inc word [es:expectedResult1]
	inc cl
	jnz testAdd8Loop
	mov word [es:expectedResult1], 0
	inc ch
	mov [es:expectedResult1], ch
	jnz testAdd8Loop
	jmp endTestWriteOk

stopAdd8Test:
	call checkKeyInput
	xor al, 0
	jnz continueAdd8
	ret

;-----------------------------------------------------------------------------
testAdd8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	add bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz add8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz add8Failed

	pushf
	pop bx
	or bx, 0x78FF
	push bx
	mov [es:inputFlags], bx

	mov cl, [es:inputVal1]
	mov al, [es:inputVal2]
	popf
	add al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz add8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz add8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

add8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAdd8Result:
	push bx
	push cx

	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	xor bl, al

	mov ax, [es:expectedResult1]
	xor bl, al
	mov cx, 0xF202
	test ah, 1
	jz add8NoC
	or cx, 0x801
add8NoC:
	test bl, 0x80
	jz add8NoOv
	xor ch, 0x08
add8NoOv:
	test bl, 0x10
	jz add8NoAC
	or cl, 0x10
add8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ADD for all some & words values.
; Uses add8 & adc8 to calculate add16.
;-----------------------------------------------------------------------------
testAdd16:
	mov si, testingAdd16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3

	xor cx, cx
testAdd16Loop:
	call getLFSR2Value
	mov [es:inputVal1], ax
	call getLFSR1Value
	mov [es:inputVal2], ax
	call calcAdd16Result
	call testAdd16Single
	xor al, 0
	jnz stopAdd16Test
continueAdd16:
	inc cx
	jnz testAdd16Loop

testAdd16End:
	jmp endTestWriteOk
stopAdd16Test:
	call checkKeyInput
	xor al, 0
	jnz continueAdd16
	ret

;-----------------------------------------------------------------------------
testAdd16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cx, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	add bx, cx
	pushf

	mov [es:testedResult1], bx
	pop cx
	mov [es:testedFlags], cx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz add16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz add16Failed

	pushf
	pop bx
	or bx, 0x78FE
	push bx
	mov [es:inputFlags], bx

	mov cx, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	add ax, cx
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz add16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz add16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

add16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAdd16Result:
	push bx
	push cx
	push dx

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]

	mov dx, ax
	xor dx, bx
	add al, bl
	adc ah, bh
	pushf
	mov [es:expectedResult1], ax
	xor dx, ax

	pop cx
	and cx, 0xFA83

	xor ax, 0
	jnz add16NoZ
	or cl, 0x40
add16NoZ:

	test dl, 0x10
	jz add16NoAC
	or cl, 0x10
add16NoAC:
	lea bx, PZSTable
	xlat
	and al, 0x04
	or cl, al
	mov [es:expectedFlags], cx

	pop dx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ADC/ADDC for all bytes & bytes values + carry.
;-----------------------------------------------------------------------------
testAdc8:
	mov si, testingAdc8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1
	mov byte [es:inputCarry], 0

	xor cx, cx
	mov [es:expectedResult1], cx
	mov [es:inputVal1], cx
	mov [es:inputVal2], cx
testAdc8CLoop:
	mov ax, [es:inputCarry]
	mov [es:expectedResult2], ax
testAdc8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcAdc8Result
	call testAdc8Single
	xor al, 0
	jnz stopAdc8Test
continueAdc8:
	inc word [es:expectedResult2]
	inc cl
	jnz testAdc8Loop
	xor ah, ah
	mov al, ch
	inc al
	mov bl, [es:inputCarry]
	xor bl, 0
	jz adc8NoInpCarry
	inc ax
adc8NoInpCarry:
	mov [es:expectedResult2], ax
	inc ch
	jnz testAdc8Loop
	cmp byte [es:inputCarry], 0
	jnz testAdc8End
	mov byte [es:inputCarry], 1
	jmp testAdc8CLoop

testAdc8End:
	mov byte [es:inputCarry], 0
	jmp endTestWriteOk
stopAdc8Test:
	call checkKeyInput
	xor al, 0
	jnz continueAdc8
	mov byte [es:inputCarry], 0
	ret

;-----------------------------------------------------------------------------
testAdc8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputCarry]
	and bl, 1
	or al, bl
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	adc bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz adc8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz adc8Failed

	pushf
	pop bx
	or bx, 0x78FE
	mov al, [es:inputCarry]
	and al, 1
	or bl, al
	push bx
	mov [es:inputFlags], bx

	mov cl, [es:inputVal1]
	mov al, [es:inputVal2]
	popf
	adc al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz adc8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz adc8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

adc8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAdc8Result:
	push bx
	push cx

	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	xor bl, al

	mov ax, [es:expectedResult2]
	mov [es:expectedResult1], al
	xor bl, al
	mov cx, 0xF202
	test ah, 1
	jz adc8NoC
	or cx, 0x801
adc8NoC:
	test bl, 0x80
	jz adc8NoOv
	xor ch, 0x08
adc8NoOv:
	test bl, 0x10
	jz adc8NoAC
	or cl, 0x10
adc8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ADC/ADDC for all some & words values + carry.
; Uses adc8 to calculate adc16.
;-----------------------------------------------------------------------------
testAdc16:
	mov si, testingAdc16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3
	mov byte [es:inputCarry], 0

	xor cx, cx
testAdc16CLoop:
testAdc16Loop:
	call getLFSR2Value
	mov [es:inputVal1], ax
	call getLFSR1Value
	mov [es:inputVal2], ax
	call calcAdc16Result
	call testAdc16Single
	xor al, 0
	jnz stopAdc16Test
continueAdc16:
	inc cx
	jnz testAdc16Loop
	cmp byte [es:inputCarry], 0
	jnz testAdc16End
	mov byte [es:inputCarry], 1
	jmp testAdc16CLoop

testAdc16End:
	mov byte [es:inputCarry], 0
	jmp endTestWriteOk
stopAdc16Test:
	call checkKeyInput
	xor al, 0
	jnz continueAdc16
	mov byte [es:inputCarry], 0
	ret

;-----------------------------------------------------------------------------
testAdc16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputCarry]
	and bl, 1
	or al, bl
	push ax
	mov [es:inputFlags], ax

	mov cx, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	adc bx, cx
	pushf

	mov [es:testedResult1], bx
	pop cx
	mov [es:testedFlags], cx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz adc16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz adc16Failed

	pushf
	pop bx
	or bx, 0x78FE
	mov al, [es:inputCarry]
	and al, 1
	or bl, al
	push bx
	mov [es:inputFlags], bx

	mov cx, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	adc ax, cx
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz adc16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz adc16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

adc16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAdc16Result:
	push bx
	push cx
	push dx

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]
	mov cl, [es:inputCarry]

	mov dx, ax
	xor dx, bx
	shr cl, 1
	adc al, bl
	adc ah, bh
	pushf
	mov [es:expectedResult1], ax
	xor dx, ax

	pop cx
	and cx, 0xFA83

	xor ax, 0
	jnz adc16NoZ
	or cl, 0x40
adc16NoZ:

	test dl, 0x10
	jz adc16NoAC
	or cl, 0x10
adc16NoAC:
	lea bx, PZSTable
	xlat
	and al, 0x04
	or cl, al
	mov [es:expectedFlags], cx

	pop dx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SUB for all bytes & bytes values.
;-----------------------------------------------------------------------------
testSub8:
	mov si, testingSub8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:expectedResult1], cx
testSub8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcSub8Result
	call testSub8Single
	xor al, 0
	jnz stopSub8Test
continueSub8:
	dec word [es:expectedResult1]
	inc cl
	jnz testSub8Loop
	mov word [es:expectedResult1], 0
	inc ch
	mov [es:expectedResult1], ch
	jnz testSub8Loop
	jmp endTestWriteOk

stopSub8Test:
	call checkKeyInput
	xor al, 0
	jnz continueSub8
	ret

;-----------------------------------------------------------------------------
testSub8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	sub bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz sub8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sub8Failed

	pushf
	pop bx
	or bx, 0x78FF
	push bx
	mov [es:inputFlags], bx

	mov cl, [es:inputVal1]
	mov al, [es:inputVal2]
	popf
	sub al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz sub8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sub8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

sub8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcSub8Result:
	push bx
	push cx

	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	xor bl, al

	mov ax, [es:expectedResult1]
	xor bl, al
	mov cx, 0xF202
	test ah, 1
	jz sub8NoC
	or cx, 0x801
sub8NoC:
	test bl, 0x80
	jz sub8NoOv
	xor ch, 0x08
sub8NoOv:
	test bl, 0x10
	jz sub8NoAC
	or cl, 0x10
sub8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SBB/SUBC for all bytes & bytes values + carry.
;-----------------------------------------------------------------------------
testSbb8:
	mov si, testingSbb8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1
	mov byte [es:inputCarry], 0

	xor cx, cx
	mov [es:expectedResult1], cx
testSbb8CLoop:
	mov ax, [es:inputCarry]
	neg ax
	mov [es:expectedResult2], ax
testSbb8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcSbb8Result
	call testSbb8Single
	xor al, 0
	jnz stopSbb8Test
continueSbb8:
	dec word [es:expectedResult2]
	inc cl
	jnz testSbb8Loop
	xor ah, ah
	mov al, ch
	inc al
	mov bl, [es:inputCarry]
	xor bl, 0
	jz sbb8NoInpCarry
	dec ax
sbb8NoInpCarry:
	mov [es:expectedResult2], ax
	inc ch
	jnz testSbb8Loop
	cmp byte [es:inputCarry], 0
	jnz testSbbEnd
	mov byte [es:inputCarry], 1
	jmp testSbb8CLoop

testSbbEnd:
	mov byte [es:inputCarry], 0
	jmp endTestWriteOk
stopSbb8Test:
	call checkKeyInput
	xor al, 0
	jnz continueSbb8
	mov byte [es:inputCarry], 0
	ret

;-----------------------------------------------------------------------------
testSbb8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputCarry]
	and bl, 1
	or al, bl
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	sbb bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz sbb8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sbb8Failed

	pushf
	pop bx
	or bx, 0x78FE
	mov al, [es:inputCarry]
	and al, 1
	or bl, al
	push bx
	mov [es:inputFlags], bx

	mov cl, [es:inputVal1]
	mov al, [es:inputVal2]
	popf
	sbb al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz sbb8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sbb8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

sbb8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcSbb8Result:
	push bx
	push cx

	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	xor bl, al

	mov ax, [es:expectedResult2]
	mov [es:expectedResult1], al
	xor bl, al
	mov cx, 0xF202
	test ah, 1
	jz sbb8NoC
	or cx, 0x801
sbb8NoC:
	test bl, 0x80
	jz sbb8NoOv
	xor ch, 0x08
sbb8NoOv:
	test bl, 0x10
	jz sbb8NoAC
	or cl, 0x10
sbb8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SUB for some words & words values.
; Uses sub8 & sbb8 to calculate sub16.
;-----------------------------------------------------------------------------
testSub16:
	mov si, testingSub16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3

	xor cx, cx
testSub16Loop:
	call getLFSR2Value
	mov [es:inputVal1], ax
	call getLFSR1Value
	mov [es:inputVal2], ax
	call calcSub16Result
	call testSub16Single
	xor al, 0
	jnz stopSub16Test
continueSub16:
	inc cx
	jnz testSub16Loop

testSub16End:
	mov byte [es:inputCarry], 0
	jmp endTestWriteOk
stopSub16Test:
	call checkKeyInput
	xor al, 0
	jnz continueSub16
	mov byte [es:inputCarry], 0
	ret

;-----------------------------------------------------------------------------
testSub16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cx, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	sub bx, cx
	pushf

	mov [es:testedResult1], bx
	pop cx
	mov [es:testedFlags], cx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz sub16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sub16Failed

	pushf
	pop bx
	or bx, 0x78FE
	mov al, [es:inputCarry]
	and al, 1
	or bl, al
	push bx
	mov [es:inputFlags], bx

	mov cx, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	sbb ax, cx
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz sub16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sub16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

sub16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcSub16Result:
	push bx
	push cx
	push dx

	mov bx, [es:inputVal1]
	mov ax, [es:inputVal2]

	mov dx, ax
	xor dx, bx
	sub al, bl
	sbb ah, bh
	pushf
	mov [es:expectedResult1], ax
	xor dx, ax

	pop cx
	and cx, 0xFA83

	xor ax, 0
	jnz sub16NoZ
	or cl, 0x40
sub16NoZ:

	test dl, 0x10
	jz sub16NoAC
	or cl, 0x10
sub16NoAC:
	lea bx, PZSTable
	xlat
	and al, 0x04
	or cl, al
	mov [es:expectedFlags], cx

	pop dx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SBB/SUBC for some words & words values + carry.
; Uses sbb8 to calculate sbb16.
;-----------------------------------------------------------------------------
testSbb16:
	mov si, testingSbb16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3
	mov byte [es:inputCarry], 0

	xor cx, cx
testSbb16CLoop:
testSbb16Loop:
	call getLFSR2Value
	mov [es:inputVal1], ax
	call getLFSR1Value
	mov [es:inputVal2], ax
	call calcSbb16Result
	call testSbb16Single
	xor al, 0
	jnz stopSbb16Test
continueSbb16:
	inc cx
	jnz testSbb16Loop
	cmp byte [es:inputCarry], 0
	jnz testSbb16End
	mov byte [es:inputCarry], 1
	jmp testSbb16CLoop

testSbb16End:
	mov byte [es:inputCarry], 0
	jmp endTestWriteOk
stopSbb16Test:
	call checkKeyInput
	xor al, 0
	jnz continueSbb16
	mov byte [es:inputCarry], 0
	ret

;-----------------------------------------------------------------------------
testSbb16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputCarry]
	and bl, 1
	or al, bl
	push ax
	mov [es:inputFlags], ax

	mov cx, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	sbb bx, cx
	pushf

	mov [es:testedResult1], bx
	pop cx
	mov [es:testedFlags], cx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz sbb16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sbb16Failed

	pushf
	pop bx
	or bx, 0x78FE
	mov al, [es:inputCarry]
	and al, 1
	or bl, al
	push bx
	mov [es:inputFlags], bx

	mov cx, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	sbb ax, cx
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz sbb16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sbb16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

sbb16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcSbb16Result:
	push bx
	push cx
	push dx

	mov bx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov cl, [es:inputCarry]

	mov dx, ax
	xor dx, bx
	shr cl, 1
	sbb al, bl
	sbb ah, bh
	pushf
	mov [es:expectedResult1], ax
	xor dx, ax

	pop cx
	and cx, 0xFA83

	xor ax, 0
	jnz sbb16NoZ
	or cl, 0x40
sbb16NoZ:

	test dl, 0x10
	jz sbb16NoAC
	or cl, 0x10
sbb16NoAC:
	lea bx, PZSTable
	xlat
	and al, 0x04
	or cl, al
	mov [es:expectedFlags], cx

	pop dx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test CMP for all bytes & bytes values.
;-----------------------------------------------------------------------------
testCmp8:
	mov si, testingCmp8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:expectedResult2], cx
testCmp8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcCmp8Result
	call testCmp8Single
	xor al, 0
	jnz stopCmp8Test
continueCmp8:
	dec word [es:expectedResult2]
	inc cl
	jnz testCmp8Loop
	mov word [es:expectedResult2], 0
	inc ch
	mov [es:expectedResult2], ch
	jnz testCmp8Loop
	jmp endTestWriteOk

stopCmp8Test:
	call checkKeyInput
	xor al, 0
	jnz continueCmp8
	ret

;-----------------------------------------------------------------------------
testCmp8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	cmp bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz cmp8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz cmp8Failed

	pushf
	pop bx
	or bx, 0x78FF
	push bx
	mov [es:inputFlags], bx

	mov cl, [es:inputVal1]
	mov al, [es:inputVal2]
	popf
	cmp al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz cmp8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz cmp8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

cmp8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcCmp8Result:
	push bx
	push cx

	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	mov [es:expectedResult1], al
	xor bl, al

	mov ax, [es:expectedResult2]
	xor bl, al
	mov cx, 0xF202
	test ah, 1
	jz cmp8NoC
	or cx, 0x801
cmp8NoC:
	test bl, 0x80
	jz cmp8NoOv
	xor ch, 0x08
cmp8NoOv:
	test bl, 0x10
	jz cmp8NoAC
	or cl, 0x10
cmp8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test NEG for all byte values.
;-----------------------------------------------------------------------------
testNeg8:
	mov si, testingNeg8Str
	call writeString
	mov si, test8InputStr
	call writeString

	mov byte [es:isTesting], 4

	xor bx, bx
	xor cx, cx
testNeg8Loop:
	mov [es:inputVal1], cl
	mov [es:expectedResult1], bx
	call calcNeg8Result
	call testNeg8Single
	xor al, 0
	jnz stopNeg8Test
continueNeg8:
	dec bx
	inc cl
	jnz testNeg8Loop
	jmp endTestWriteOk

stopNeg8Test:
	call checkKeyInput
	xor al, 0
	jnz continueNeg8
	ret

;-----------------------------------------------------------------------------
testNeg8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal1]
	popf
	neg bl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz neg8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz neg8Failed

	pushf
	pop bx
	or bx, 0x78FF
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal1]
	popf
	neg al
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz neg8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz neg8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

neg8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcNeg8Result:
	push bx
	push cx

	mov bl, [es:inputVal1]
	mov ax, [es:expectedResult1]
	xor bl, al
	mov cx, 0xF202
	test ah, 1
	jz neg8NoC
	or cx, 0x801
neg8NoC:
	test bl, 0x80
	jz neg8NoOv
	xor ch, 0x08
neg8NoOv:
	test bl, 0x10
	jz neg8NoAC
	or cl, 0x10
neg8NoAC:
	lea bx, PZSTable
	xlat
	or cl, al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; run all shift/rotate instructions for a lot of time.
;-----------------------------------------------------------------------------
runShiftRotate:
	mov si, testingRol8Str
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
	xor dx, dx
testShiftLoop:
	mov [es:inputVal1], dl
	mov [es:inputVal2], cx
	rol al, cl
	ror bl, cl
	rcr ax, cl
	rcl bx, cl
	shl al, cl
	shr bl, cl
	sar ax, cl
	rol bl, 1
	ror ah, 1
	rcr bx, 1
	rcl ax, 3
	shl bl, 17
	shr al, 7
	sar bx, 9
	shr bl, 1
	rol ah, 3
	inc cx
	jnz testShiftLoop
	inc dl
	jnz testShiftLoop
	jmp endTestWriteOk

;-----------------------------------------------------------------------------
; Test ROL for all byte & 5bit values.
;-----------------------------------------------------------------------------
testRol8:
	mov si, testingRol8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testRol8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcRol8Result
	call testRol8Single
	xor al, 0
	jnz stopRol8Test
continueRol8:
	inc cx
	jnz testRol8Loop
	jmp endTestWriteOk

stopRol8Test:
	call checkKeyInput
	xor al, 0
	jnz continueRol8
	ret

;-----------------------------------------------------------------------------
testRol8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	mov al, cl
	and al, 0x1F
	jnz rol8Normal
	test bl, 0x80
	jz rol8Normal
	or word [es:expectedFlags], 0x0800
rol8Normal:

	popf
	rol bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz rol8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rol8Failed

	mov cl, [es:inputVal1]
	mov al, cl
	and al, 0xE0
	pushf
	pop bx
	or bx, 0x78FF
	cmp al, 0x20
	jnz rol8NormalC2
	and bx, 0xFFFE
rol8NormalC2:
	cmp al, 0x30
	jnz rol8NormalV2
	and bx, 0xF7FF
rol8NormalV2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	or byte [es:expectedFlags], 0xD4
	mov ah, cl
	and ah, 0x1F
	jnz rol8Normal2
	and word [es:expectedFlags], 0xF7FF
	and bx, 0x0001
	jz rol8NormalC3
	or bx, 0x0800
rol8NormalC3:
	or [es:expectedFlags], bx
	test al, 0x80
	jz rol8Normal2
	xor word [es:expectedFlags], 0x0800
rol8Normal2:
	popf
	rol al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz rol8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rol8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

rol8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcRol8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	and bl, 0x1F
	jz rol8NoOv
rol8Loop:
	add al, al
	jnc rol8NoC
	or al, 0x01
rol8NoC:
	dec bl
	jnz rol8Loop

rol8SetRes:
	mov ah, al
	test ah, 0x01
	jz rol8NoCy
	or cl, 0x01
	xor ah, 0x80
rol8NoCy:
	test ah, 0x80
	jz rol8NoOv
	or ch, 0x08
rol8NoOv:
	mov [es:expectedResult1], al
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ROR for all byte & 5bit values.
;-----------------------------------------------------------------------------
testRor8:
	mov si, testingRor8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testRor8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcRor8Result
	call testRor8Single
	xor al, 0
	jnz stopRor8Test
continueRor8:
	inc cx
	jnz testRor8Loop
	jmp endTestWriteOk

stopRor8Test:
	call checkKeyInput
	xor al, 0
	jnz continueRor8
	ret

;-----------------------------------------------------------------------------
testRor8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]

	popf
	ror bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz ror8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz ror8Failed

	mov cl, [es:inputVal1]
	mov al, cl
	and al, 0xE0
	pushf
	pop bx
	or bx, 0x78FF
	cmp al, 0x20
	jnz ror8NormalC2
	and bx, 0xFFFE
ror8NormalC2:
	cmp al, 0x30
	jnz ror8NormalV2
	and bx, 0xF7FF
ror8NormalV2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	or byte [es:expectedFlags], 0xD4
	mov ah, cl
	and ah, 0x1F
	jnz ror8Normal2
	and word [es:expectedFlags], 0xF7FF
	and bx, 0x0001
	or [es:expectedFlags], bx
	test al, 0x40
	jz ror8NormalV3
	xor word [es:expectedFlags], 0x0800
ror8NormalV3:
	test al, 0x80
	jz ror8Normal2
	xor word [es:expectedFlags], 0x0800
ror8Normal2:
	popf
	ror al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz ror8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz ror8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

ror8Failed:
	call printFailedResult8
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcRor8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	mov ah, al
	and bl, 0x1F
	jz ror8NoCy
	and bl, 0x07
	jz ror8SetRes
	neg bl
	and bl, 0x07
ror8Loop:
	add ax, ax
	jnc ror8NoC
	or al, 0x01
ror8NoC:
	dec bl
	jnz ror8Loop

ror8SetRes:
	test al, 0x80
	jz ror8NoCy
	or cl, 0x01
ror8NoCy:
	test ah, 0x40
	jz ror8NoOv
	or ch, 0x08
ror8NoOv:
	test ah, 0x80
	jz ror8NoOv2
	xor ch, 0x08
ror8NoOv2:
	mov [es:expectedResult1], ah
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test RCL/ROLC for all byte & 5bit values.
;-----------------------------------------------------------------------------
testRcl8:
	mov si, testingRcl8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testRcl8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcRcl8Result
	call testRcl8Single
	xor al, 0
	jnz stopRcl8Test
continueRcl8:
	inc cx
	jnz testRcl8Loop
	jmp endTestWriteOk

stopRcl8Test:
	call checkKeyInput
	xor al, 0
	jnz continueRcl8
	ret

;-----------------------------------------------------------------------------
testRcl8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov cl, [es:inputVal1]
	test cl, 0x80
	jz rcl8NormalC1
	or al, 0x01
rcl8NormalC1:
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal2]

	popf
	rcl bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz rcl8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcl8Failed

	pushf
	pop bx
	or bx, 0x78FF
	mov cl, [es:inputVal1]
	test cl, 0x80
	jnz rcl8NormalC2
	and bl, 0xFE
rcl8NormalC2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	or byte [es:expectedFlags], 0xD4
	popf
	rcl al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz rcl8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcl8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

rcl8Failed:
	call printFailedResult8
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcRcl8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov ah, [es:inputVal2]
	xor al, al
	test bl, 0x80
	jz rcl8NoC1
	or al, 0x80
rcl8NoC1:
	and bl, 0x1F
	jz rcl8SetRes
rcl8Loop:
	add ax, ax
	jnc rcl8NoC
	or al, 0x80
rcl8NoC:
	dec bl
	jnz rcl8Loop

rcl8SetRes:
	test al, 0x80
	jz rcl8NoCy
	or cl, 0x01
	or ch, 0x08
rcl8NoCy:
	test ah, 0x80
	jz rcl8NoOv
	xor ch, 0x08
rcl8NoOv:
	mov [es:expectedResult1], ah
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test RCL/ROLC for some word & all 5bit values.
;-----------------------------------------------------------------------------
testRcl16Rnd:
	mov si, testingRcl16Str
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
testRcl16RndLoop:
	call getLFSR1Value
	mov [es:inputVal1], cl
	mov [es:inputVal2], ax
	call calcRcl16Result
	call testRcl16Single
	xor al, 0
	jnz stopRcl16RndTest
continueRcl16Rnd:
	inc cx
	jnz testRcl16RndLoop
	jmp endTestWriteOk

stopRcl16RndTest:
	call checkKeyInput
	xor al, 0
	jnz continueRcl16Rnd
	ret

;-----------------------------------------------------------------------------
; Test RCL/ROLC for all word & 5bit values.
;-----------------------------------------------------------------------------
testRcl16:
	mov si, testingRcl16Str
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
	xor dx, dx
testRcl16Loop:
	mov [es:inputVal1], dl
	mov [es:inputVal2], cx
	call calcRcl16Result
	call testRcl16Single
	xor al, 0
	jnz stopRcl16Test
continueRcl16:
	inc cx
	jnz testRcl16Loop
	inc dl
	jnz testRcl16Loop
	jmp endTestWriteOk

stopRcl16Test:
	call checkKeyInput
	xor al, 0
	jnz continueRcl16
	ret

;-----------------------------------------------------------------------------
testRcl16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov cl, [es:inputVal1]
	test cl, 0x80
	jz rcl16NormalC1
	or al, 0x01
rcl16NormalC1:
	push ax
	mov [es:inputFlags], ax

	mov bx, [es:inputVal2]

	popf
	rcl bx, cl
	pushf

	mov [es:testedResult1], bx
	pop cx
	mov [es:testedFlags], cx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz rcl16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcl16Failed

	pushf
	pop bx
	or bx, 0x78FF
	mov cl, [es:inputVal1]
	test cl, 0x80
	jnz rcl16NormalC2
	and bl, 0xFE
rcl16NormalC2:
	push bx
	mov [es:inputFlags], bx

	mov ax, [es:inputVal2]
	or byte [es:expectedFlags], 0xD4
	popf
	rcl ax, cl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz rcl16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcl16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

rcl16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcRcl16Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov bh, bl
	and bh, 0x80
	and bl, 0x1F
	jz rcl16SetRes
rcl16Loop:
	add bh, bh
	adc ax, ax
	jnc rcl16NoC
	or bh, 0x80
rcl16NoC:
	dec bl
	jnz rcl16Loop

rcl16SetRes:
	test bh, 0x80
	jz rcl16NoCy
	or cl, 0x01
	or ch, 0x08
rcl16NoCy:
	test ah, 0x80
	jz rcl16NoOv
	xor ch, 0x08
rcl16NoOv:
	mov [es:expectedResult1], ax
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test RCR/RORC for all byte & 5bit values.
;-----------------------------------------------------------------------------
testRcr8:
	mov si, testingRcr8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testRcr8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcRcr8Result
	call testRcr8Single
	xor al, 0
	jnz stopRcr8Test
continueRcr8:
	inc cx
	jnz testRcr8Loop
	jmp endTestWriteOk

stopRcr8Test:
	call checkKeyInput
	xor al, 0
	jnz continueRcr8
	ret

;-----------------------------------------------------------------------------
testRcr8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov cl, [es:inputVal1]
	test cl, 0x80
	jz rcr8NormalC1
	or al, 0x01
rcr8NormalC1:
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal2]

	popf
	rcr bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz rcr8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcr8Failed

	pushf
	pop bx
	or bx, 0x78FF
	mov cl, [es:inputVal1]
	test cl, 0x80
	jnz rcr8NormalC2
	and bl, 0xFE
rcr8NormalC2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	or byte [es:expectedFlags], 0xD4
	popf
	rcr al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz rcr8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcr8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

rcr8Failed:
	call printFailedResult8
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcRcr8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov ah, [es:inputVal2]
	xor al, al
	test bl, 0x80
	jz rcr8NoC1
	or al, 0x80
rcr8NoC1:
	and bl, 0x1F
	jz rcr8SetRes
	mov bh, 9*4
	sub bh, bl
rcr8Loop:
	add ax, ax
	jnc rcr8NoC
	or al, 0x80
rcr8NoC:
	dec bh
	jnz rcr8Loop

rcr8SetRes:
	test al, 0x80
	jz rcr8NoCy
	or cl, 0x01
rcr8NoCy:
	test ah, 0x40
	jz rcr8NoOv
	or ch, 0x08
rcr8NoOv:
	test ah, 0x80
	jz rcr8NoOv2
	xor ch, 0x08
rcr8NoOv2:
	mov [es:expectedResult1], ah
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test RCR/RORC for some word & and 5bit values.
;-----------------------------------------------------------------------------
testRcr16Rnd:
	mov si, testingRcr16Str
 	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
testRcr16RndLoop:
	call getLFSR1Value
	mov [es:inputVal1], cl
	mov [es:inputVal2], ax
	call calcRcr16Result
	call testRcr16Single
	xor al, 0
	jnz stopRcr16RndTest
continueRcr16Rnd:
	inc cx
	jnz testRcr16RndLoop
	jmp endTestWriteOk

stopRcr16RndTest:
	call checkKeyInput
	xor al, 0
	jnz continueRcr16Rnd
	ret

;-----------------------------------------------------------------------------
; Test RCR/RORC for all word & 5bit values.
;-----------------------------------------------------------------------------
testRcr16:
	mov si, testingRcr16Str
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
	xor dx, dx
testRcr16Loop:
	mov [es:inputVal1], dl
	mov [es:inputVal2], cx
	call calcRcr16Result
	call testRcr16Single
	xor al, 0
	jnz stopRcr16Test
continueRcr16:
	inc cx
	jnz testRcr16Loop
	inc dl
	jnz testRcr16Loop
	jmp endTestWriteOk

stopRcr16Test:
	call checkKeyInput
	xor al, 0
	jnz continueRcr16
	ret

;-----------------------------------------------------------------------------
testRcr16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov cl, [es:inputVal1]
	test cl, 0x80
	jz rcr16NormalC1
	or al, 0x01
rcr16NormalC1:
	push ax
	mov [es:inputFlags], ax

	mov bx, [es:inputVal2]

	popf
	rcr bx, cl
	pushf

	mov [es:testedResult1], bx
	pop cx
	mov [es:testedFlags], cx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz rcr16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcr16Failed

	pushf
	pop bx
	or bx, 0x78FF
	mov cl, [es:inputVal1]
	test cl, 0x80
	jnz rcr16NormalC2
	and bl, 0xFE
rcr16NormalC2:
	push bx
	mov [es:inputFlags], bx

	mov ax, [es:inputVal2]
	or byte [es:expectedFlags], 0xD4
	popf
	rcr ax, cl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz rcr16Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz rcr16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

rcr16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcRcr16Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov bh, bl
	and bh, 0x80
	and bl, 0x1F
	jz rcr16SetRes
	neg bl
	add bl, 17*2
rcr16Loop:
	add bh, bh
	adc ax, ax
	jnc rcr16NoC
	or bh, 0x80
rcr16NoC:
	dec bl
	jnz rcr16Loop

rcr16SetRes:
	test bh, 0x80
	jz rcr16NoCy
	or cl, 0x01
rcr16NoCy:
	test ah, 0x40
	jz rcr16NoOv
	or ch, 0x08
rcr16NoOv:
	test ah, 0x80
	jz rcr16NoOv2
	xor ch, 0x08
rcr16NoOv2:
	mov [es:expectedResult1], ax
	mov [es:expectedFlags], cx
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SHL for all byte & 5bit values.
;-----------------------------------------------------------------------------
testShl8:
	mov si, testingShl8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testShl8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcShl8Result
	call testShl8Single
	xor al, 0
	jnz stopShl8Test
continueShl8:
	inc cx
	jnz testShl8Loop
	jmp endTestWriteOk

stopShl8Test:
	call checkKeyInput
	xor al, 0
	jnz continueShl8
	ret

;-----------------------------------------------------------------------------
testShl8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]
	mov al, cl
	and al, 0x1F
	jnz shl8Normal
	test bl, 0x80
	jz shl8Normal
	or word [es:expectedFlags], 0x0800
shl8Normal:

	popf
	shl bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz shl8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz shl8Failed

	mov cl, [es:inputVal1]
	mov al, cl
	and al, 0xE0
	pushf
	pop bx
	or bx, 0x78FF
	cmp al, 0x20
	jnz shl8NormalC2
	and bx, 0xFFFE
shl8NormalC2:
	cmp al, 0x30
	jnz shl8NormalV2
	and bx, 0xF7FF
shl8NormalV2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	mov ah, cl
	and ah, 0x1F
	jnz shl8Normal2
	and word [es:expectedFlags], 0xF7FF
	and bx, 0x0001
	jz shl8NormalC3
	or bx, 0x0800
shl8NormalC3:
	or [es:expectedFlags], bx
	test al, 0x80
	jz shl8Normal2
	xor word [es:expectedFlags], 0x0800
shl8Normal2:
	popf
	shl al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz shl8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz shl8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

shl8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcShl8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	and bl, 0x1F
	jz shl8NoOv
shl8Loop:
	xor ah, ah
	add al, al
	jnc shl8NoC
	mov ah, 0x01
shl8NoC:
	dec bl
	jnz shl8Loop

shl8SetRes:
	or ah, al
	test ah, 0x01
	jz shl8NoCy
	or cl, 0x01
	xor ah, 0x80
shl8NoCy:
	test ah, 0x80
	jz shl8NoOv
	or ch, 0x08
shl8NoOv:
	mov [es:expectedResult1], al
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or ax, cx
	mov [es:expectedFlags], ax
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SHR for all byte & 5bit values.
;-----------------------------------------------------------------------------
testShr8:
	mov si, testingShr8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testShr8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcShr8Result
	call testShr8Single
	xor al, 0
	jnz stopShr8Test
continueShr8:
	inc cx
	jnz testShr8Loop
	jmp endTestWriteOk

stopShr8Test:
	call checkKeyInput
	xor al, 0
	jnz continueShr8
	ret

;-----------------------------------------------------------------------------
testShr8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]

	popf
	shr bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz shr8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz shr8Failed

	mov cl, [es:inputVal1]
	mov al, cl
	and al, 0xE0
	pushf
	pop bx
	or bx, 0x78FF
	cmp al, 0x20
	jnz shr8NormalC2
	and bx, 0xFFFE
shr8NormalC2:
	cmp al, 0x30
	jnz shr8NormalV2
	and bx, 0xF7FF
shr8NormalV2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	mov ah, cl
	and ah, 0x1F
	jnz shr8Normal2
	and bx, 0x0001
	or [es:expectedFlags], bx
shr8Normal2:
	popf
	shr al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz shr8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz shr8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

shr8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcShr8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	mov ah, al
	and bl, 0x1F
	jz shr8NoCy
	xor ah, ah
	cmp bl, 8
	jz shr8SetRes
	jnc shr8NoOv2
	neg bl
	and bl, 0x07
shr8Loop:
	add ax, ax
	dec bl
	jnz shr8Loop

shr8SetRes:
	test al, 0x80
	jz shr8NoCy
	or cl, 0x01
shr8NoCy:
	test ah, 0x40
	jz shr8NoOv
	or ch, 0x08
shr8NoOv:
	test ah, 0x80
	jz shr8NoOv2
	xor ch, 0x08
shr8NoOv2:
	mov al, ah
	mov [es:expectedResult1], al
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or ax, cx
	mov [es:expectedFlags], ax
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test SAR/SHRA for all byte & 5bit values.
;-----------------------------------------------------------------------------
testSar8:
	mov si, testingSar8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testSar8Loop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcSar8Result
	call testSar8Single
	xor al, 0
	jnz stopSar8Test
continueSar8:
	inc cx
	jnz testSar8Loop
	jmp endTestWriteOk

stopSar8Test:
	call checkKeyInput
	xor al, 0
	jnz continueSar8
	ret

;-----------------------------------------------------------------------------
testSar8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov bl, [es:inputVal2]

	popf
	sar bl, cl
	pushf

	mov [es:testedResult1], bl
	pop cx
	mov [es:testedFlags], cx
	mov al, [es:expectedResult1]
	xor al, bl
	jnz sar8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sar8Failed

	mov cl, [es:inputVal1]
	mov al, cl
	and al, 0xE0
	pushf
	pop bx
	or bx, 0x78FF
	cmp al, 0x20
	jnz sar8NormalC2
	and bx, 0xFFFE
sar8NormalC2:
	cmp al, 0x30
	jnz sar8NormalV2
	and bx, 0xF7FF
sar8NormalV2:
	push bx
	mov [es:inputFlags], bx

	mov al, [es:inputVal2]
	mov ah, cl
	and ah, 0x1F
	jnz sar8Normal2
	and bx, 0x0001
	or [es:expectedFlags], bx
sar8Normal2:
	popf
	sar al, cl
	pushf

	mov [es:testedResult1], al
	pop cx
	mov [es:testedFlags], cx
	mov bl, [es:expectedResult1]
	xor al, bl
	jnz sar8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz sar8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

sar8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcSar8Result:
	push bx
	push cx

	mov cx, 0xF202
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	mov ah, al
	and bl, 0x1F
	jz sar8NoCy
	cbw 
	cmp bl, 8
	jnc sar8SetRes
	neg bl
	and bl, 0x07
sar8Loop:
	add ax, ax
	dec bl
	jnz sar8Loop

sar8SetRes:
	test al, 0x80
	jz sar8NoCy
	or cl, 0x01
sar8NoCy:
	test ah, 0x40
	jz sar8NoOv
	or ch, 0x08
sar8NoOv:
	test ah, 0x80
	jz sar8NoOv2
	xor ch, 0x08
sar8NoOv2:
	mov al, ah
	mov [es:expectedResult1], al
	lea bx, PZSTable
	xlat
	mov ah, 0xf2
	or ax, cx
	mov [es:expectedFlags], ax
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test unsigned multiplication of all byte values.
;-----------------------------------------------------------------------------
testMulu8:
	mov si, testingMulu8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:inputVal1], cx
	mov [es:inputVal2], cx
testMulu8Loop2:
	mov [es:inputVal2], ch
	xor bx, bx
	mov [es:expectedResult1], bx
testMulu8Loop:
	mov [es:inputVal1], cl
	mov ax, [es:muluFlags]
	mov bx, [es:expectedResult1]
	xor bh, 0
	jz noMulu8Overflow
	or ax, 0x0801
noMulu8Overflow:
	mov [es:expectedFlags], ax
	call testMulu8Single
	xor al, 0
	jnz stopMuluTest
continueMulu8:
	xor bx, bx
	mov bl, ch
	add [es:expectedResult1], bx
	inc cl
	jnz testMulu8Loop
	inc ch
	jnz testMulu8Loop2
	jmp endTestWriteOk

stopMuluTest:
	call checkKeyInput
	xor al, 0
	jnz continueMulu8
	ret

;-----------------------------------------------------------------------------
testMulu8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	mul bl
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz mulu8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz mulu8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov cl, [es:inputVal2]
	popf
	mul cl
	pushf

	mov [es:testedResult1], ax
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz mulu8Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz mulu8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

mulu8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test signed multiplication of all byte values.
;-----------------------------------------------------------------------------
testMuls8:
	mov si, testingMuls8Str
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
	mov [es:inputVal2], cx
testMuls8Loop:
	mov bx, [es:expectedResult1]
	mov al, ch
	cbw
	add bx, ax
	cmp cl, 0x80
	jnz noMuls8Neg
	neg bx
noMuls8Neg:
	mov [es:inputVal1], cl
	xor cl, 0
	jnz skipMuls8Val2
	xor bx, bx
	mov [es:inputVal2], ch
skipMuls8Val2:
	mov [es:expectedResult1], bx
	mov ax, 0xF242
	sar bx, 7
	jz noMuls8Overflow
	not bx
	xor bx, 0
	jz noMuls8Overflow
	or ax, 0x0801
noMuls8Overflow:
	mov [es:expectedFlags], ax
	call testMuls8Single
	xor al, 0
	jnz stopMuls8Test
continueMuls8:
	inc cx
	jnz testMuls8Loop
	jmp endTestWriteOk

stopMuls8Test:
	call checkKeyInput
	xor al, 0
	jnz continueMuls8
	ret

;-----------------------------------------------------------------------------
testMuls8Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	popf
	imul bl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz muls8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz muls8Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov cl, [es:inputVal2]
	popf
	imul cl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz muls8Failed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz muls8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

muls8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test unsigned multiplication of some word values.
;-----------------------------------------------------------------------------
testMulu16:
	mov si, testingMulu16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3

	xor cx, cx
testMulu16Loop:
	call getLFSR2Value
	mov bx, ax
	call getLFSR1Value
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	call calcMulu16Result
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], dx
	mov ax, [es:muluFlags]
	xor dx, 0
	jz noMulu16Overflow
	or ax, 0x0801
noMulu16Overflow:
	mov [es:expectedFlags], ax
	call testMulu16Single
	xor al, 0
	jnz stopMulu16Test
continueMulu16:
	inc cx
	jnz testMulu16Loop
	jmp endTestWriteOk

stopMulu16Test:
	call checkKeyInput
	xor al, 0
	jnz continueMulu16
	ret

;-----------------------------------------------------------------------------
testMulu16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	mul bx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz mulu16Failed
	mov cx, [es:expectedResult2]
	xor dx, cx
	jnz mulu16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz mulu16Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov cx, [es:inputVal2]
	popf
	mul cx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz mulu16Failed
	mov cx, [es:expectedResult2]
	xor dx, cx
	jnz mulu16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz mulu16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

mulu16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
calcMulu16Result:	; AX & BX is input, AX & DX is output
	push cx

	mov di, ax
	xor si, si
	xor ax, ax
	xor dx, dx

	mov cx, 16
calcMulu16loop:
	shr bx, 1
	jnc mulu16NoBit
	add ax, di
	adc dx, si
mulu16NoBit:
	add di, di
	adc si, si
	loop calcMulu16loop

	pop cx
	ret

;-----------------------------------------------------------------------------
; Test signed multiplication of all word values.
;-----------------------------------------------------------------------------
testMuls16:
	mov si, testingMuls16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3

	xor cx, cx
testMuls16Loop:
	call getLFSR2Value
	mov bx, ax
	call getLFSR1Value
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	call calcMuls16Result
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], dx
	mov bx, 0xF242
	sar ax, 15
	xor ax, dx
	jz noMuls16Overflow
	or bx, 0x0801
noMuls16Overflow:
	mov [es:expectedFlags], bx
	call testMuls16Single
	xor al, 0
	jnz stopMuls16Test
continueMuls16:
	inc cx
	jnz testMuls16Loop
	jmp endTestWriteOk

stopMuls16Test:
	call checkKeyInput
	xor al, 0
	jnz continueMuls16
	ret

;-----------------------------------------------------------------------------
testMuls16Single:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	imul bx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz muls16Failed
	mov cx, [es:expectedResult2]
	xor dx, cx
	jnz muls16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz muls16Failed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov cx, [es:inputVal2]
	popf
	imul cx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz muls16Failed
	mov cx, [es:expectedResult2]
	xor dx, cx
	jnz muls16Failed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz muls16Failed

	xor ax, ax
	pop cx
	pop bx
	ret

muls16Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
calcMuls16Result:	; AX & BX is input, AX & DX is output
	push cx

	mov di, ax
	mov si, ax
	sar si, 16
	xor ax, ax
	xor dx, dx

	mov cx, 32
calcMuls16loop:
	sar bx, 1
	jnc muls16NoBit
	add ax, di
	adc dx, si
muls16NoBit:
	add di, di
	adc si, si
	loop calcMuls16loop

	pop cx
	ret

;-----------------------------------------------------------------------------
testMulsImOpcode:
	imul ax, bx, 0x1234
	retf
;-----------------------------------------------------------------------------
; Test signed immediate multiplication of some word values.
;-----------------------------------------------------------------------------
testMulsIm:
	mov si, testingMulsIm16Str
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3
	mov si, testMulsImOpcode
	mov di, selfModifyingCode
	mov cx, 5
	rep movsb

	xor cx, cx
testMulsImLoop:
	call getLFSR2Value
	mov bx, ax
	call getLFSR1Value
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	mov [es:selfModifyingCode+2], ax
	call calcMuls16Result
	mov [es:expectedResult1], ax
	mov bx, 0xF242
	sar ax, 15
	xor ax, dx
	jz noMulsImOverflow
	or bx, 0x0801
noMulsImOverflow:
	mov [es:expectedFlags], bx
	mov dx, cx
	mov [es:expectedResult2], dx
	call testMulsImSingle
	xor al, 0
	jnz stopMulsImTest
continueMulsIm:
	inc cx
	jnz testMulsImLoop
	jmp endTestWriteOk

stopMulsImTest:
	call checkKeyInput
	xor al, 0
	jnz continueMulsIm
	ret

;-----------------------------------------------------------------------------
testMulsImSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	call 0x0000:selfModifyingCode
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz mulsImFailed
	mov cx, [es:expectedResult2]
	cmp dx, cx
	jnz mulsImFailed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz mulsImFailed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal1]
	mov bx, [es:inputVal2]
	popf
	call 0x0000:selfModifyingCode
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop bx
	mov [es:testedFlags], bx
	mov cx, [es:expectedResult1]
	xor ax, cx
	jnz mulsImFailed
	mov cx, [es:expectedResult2]
	xor dx, cx
	jnz mulsImFailed
	mov cx, [es:expectedFlags]
	xor bx, cx
	jnz mulsImFailed

	xor ax, ax
	pop cx
	pop bx
	ret

mulsImFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
testMulsIm8Opcode:
	imul ax, bx, 0x12
	retf
;-----------------------------------------------------------------------------
; Test signed multiplication of all byte values.
;-----------------------------------------------------------------------------
testMulsIm8:
	mov si, testingMuls168Str
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2
	mov si, testMulsIm8Opcode
	mov di, selfModifyingCode
	mov cx, 4
	rep movsb

	xor cx, cx
testMulsIm8Loop:
	call getLFSR2Value
	mov bx, ax
	call getLFSR1Value
	cbw
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	mov [es:selfModifyingCode+2], al
	call calcMuls16Result
	mov [es:expectedResult1], ax
	mov bx, 0xF242
	sar ax, 15
	xor ax, dx
	jz noMulsIm8Overflow
	or bx, 0x0801
noMulsIm8Overflow:
	mov [es:expectedFlags], bx
	mov dx, cx
	mov [es:expectedResult2], dx
	call testMulsImSingle
	xor al, 0
	jnz stopMulsIm8Test
continueMulsIm8:
	inc cx
	jnz testMulsIm8Loop
	jmp endTestWriteOk

stopMulsIm8Test:
	call checkKeyInput
	xor al, 0
	jnz continueMulsIm8
	ret

;-----------------------------------------------------------------------------
; Test unsigned multiplication + addition of all word & byte values.
;-----------------------------------------------------------------------------
testAad:
	mov si, testingAadStr
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2
	mov byte [es:selfModifyingCode], 0xD5	; AAD
	mov byte [es:selfModifyingCode+2], 0xCB	; RETF

	xor cx, cx
	xor dx, dx
testAadLoop2:
	mov byte [es:expectedResult2], 0
	mov [es:inputVal1], dl
	mov [es:selfModifyingCode+1], dl	; multiplicand
testAadLoop:
	mov [es:inputVal2], cx
	call calcAadResult
	call testAadSingle
	xor al, 0
	jnz stopAadTest
continueAad:
	inc cl
	jnz testAadLoop
	add [es:expectedResult2], dl
	inc ch
	jnz testAadLoop
	inc dl
	jnz testAadLoop2
	jmp endTestWriteOk

stopAadTest:
	call checkKeyInput
	xor al, 0
	jnz continueAad
	ret

;-----------------------------------------------------------------------------
testAadSingle:
	push bx
	push cx
	push dx

	xor cx, cx
	mov al, [es:inputVal2+1]
	mov bl, [es:inputVal1]
	mul bl
	shr ax, 3
	and ax, 0x1000
	jz aadNoCV
	or cx, 0x0801
aadNoCV:
	xor ax, 0x1000
	mul ax						; Set magical C & V flags to inverse of result

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal2]
	popf
	call 0x0000:selfModifyingCode
	pushf

	mov [es:testedResult1], ax
	pop dx
	mov [es:testedFlags], dx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aadFailed
	mov bx, [es:expectedFlags]
	xor dx, bx
	jnz aadFailed

	div bx
	pushf
	pop ax
	and ax, 0x801
	cmp ax, cx
	jnz aadFailed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal2]
	popf
	call 0x0000:selfModifyingCode
	pushf

	mov [es:testedResult1], ax
	pop dx
	mov [es:testedFlags], dx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aadFailed
	mov bx, [es:expectedFlags]
	xor dx, bx
	jnz aadFailed

	xor ax, ax
	pop dx
	pop cx
	pop bx
	ret

aadFailed:
	call printFailedResult
	mov ax, 1
	pop dx
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAadResult:
	mov ah, [es:inputVal2]
	mov al, [es:expectedResult2]
	add al, ah
	pushf
	xor ah, ah
	mov [es:expectedResult1], ax
	pop ax							; All flags are from the last add.
	mov [es:expectedFlags], ax
	ret

;-----------------------------------------------------------------------------
; Test unsigned division of all word/byte values.
;-----------------------------------------------------------------------------
testDivu8:
	mov si, testingDivuStr
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
	xor dx, dx
testDivu8Loop:
	mov [es:inputVal1], dl
	mov [es:inputVal2], cx
	call calcDivu8Result
	call testDivu8Single
	xor al, 0
	jnz stopDivu8Test
continueDivu8:
	inc cx
	jnz testDivu8Loop
	inc dl
	jnz testDivu8Loop
	jmp endTestWriteOk

stopDivu8Test:
	call checkKeyInput
	xor al, 0
	jnz continueDivu8
	ret
;-----------------------------------------------------------------------------
testDivu8Single:
	push bx
	push cx
	push dx

	mov byte [es:testedException], 0
	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	div bl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divu8Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divu8Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divu8Failed

	mov byte [es:testedException], 0
	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	div cl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divu8Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divu8Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divu8Failed

	pop dx
	pop cx
	pop bx
	xor ax, ax
	ret

divu8Failed:
	call printFailedResult
	pop dx
	pop cx
	pop bx
	mov ax, 1
	ret
;-----------------------------------------------------------------------------
calcDivu8Result:
	push bx
	push cx
	push dx

	mov byte [es:expectedException], 0
	mov cx, 0xF202				; Expected flags
	call getLFSR1Value
	and al, 0x10
	imul al						; Set magical C & V flags depending on al
	jnc divu8NoCV
	or cx, 0x0801				; Carry & Overflow
divu8NoCV:

	xor bx, bx
	mov bh, [es:inputVal1]
	mov ax, [es:inputVal2]
	cmp ah, bh
	jnc divu8Error
	shr bx, 1
	neg bx
	mov dl, 8
divu8Loop:
	add ax, bx
	jc divu8NoBit
	sub ax, bx
divu8NoBit:
	adc ax, ax
	dec dl
	jnz divu8Loop

divu8SetRes:
	cmp ah, 0
	jnz divu8Done
	test al, 1
	jz divu8Done
divu8SetZ:
	or cl, 0x40					; Set Zero flag
divu8Done:
	mov [es:expectedResult1], ax
	mov [es:expectedFlags], cx
	pop dx
	pop cx
	pop bx
	ret
divu8Error:
	mov byte [es:expectedException], 1
	neg bh
	jz divu8Zero
	shr bx, 2
	mov dx, ax
	and dl, 0xC0
	add dx, bx
	jz divu8SetZ
	add dx, bx
	add dx, bx
	jz divu8SetZ
	jmp divu8Done
divu8Zero:
	test ax, 0x3FC0
	jz divu8SetZ
	jmp divu8Done

;-----------------------------------------------------------------------------
; Test signed division of all word/byte values.
;-----------------------------------------------------------------------------
testDivs8:
	mov si, testingDivsStr
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
	xor dx, dx
testDivs8Loop:
	mov [es:inputVal1], dl
	mov [es:inputVal2], cx
	call calcDivs8Result
	call testDivs8Single
	xor al, 0
	jnz stopDivs8Test
continue8Divs:
	mov byte [es:isTesting], 2
	inc cx
	jnz testDivs8Loop
	inc dl
	jnz testDivs8Loop
	jmp endTestWriteOk

stopDivs8Test:
	call checkKeyInput
	xor al, 0
	jnz continue8Divs
	ret
;-----------------------------------------------------------------------------
testDivs8Single:
	push bx
	push cx

	mov byte [es:testedException], 0
	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bl, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	idiv bl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divs8Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divs8Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divs8Failed

	mov byte [es:testedException], 0
	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov cl, [es:inputVal1]
	mov ax, [es:inputVal2]
	popf
	idiv cl
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divs8Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divs8Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divs8Failed

	xor ax, ax
	pop cx
	pop bx
	ret

divs8Failed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcDivs8Result:
	push bx
	push cx
	push dx

	mov byte [es:expectedException], 0
	mov al, [es:inputVal1]
	cbw
	mov bx, ax
	mov ax, [es:inputVal2]
	mov [es:expectedResult1], ax
	mov dl, ah
	mov dh, ah
	xor dh, bh
	cmp bx, 0
	jz divs8Zero
	jns .den8Pos
	neg bx
.den8Pos:
	cmp ax, 0
	jz divs8Done
	jns .enum8Pos
	neg ax
.enum8Pos:
	shl bx, 7
	cmp ax, bx
	jnc divs8ErrCnt
	xor cx, cx
	neg bx
	mov cl, 8
divs8Loop:
	add ax, bx
	jc divs8NoBit
	sub ax, bx
divs8NoBit:
	adc ax, ax
	loop divs8Loop

divs8SetRes:
	cmp dh, 0
	jns result8Pos
	neg al
result8Pos:
	cmp dl, 0
	jns rest8Pos
	neg ah
rest8Pos:
	mov [es:expectedResult1], ax
divs8Done:
	mov dx, 0xF202				; Expected flags
	lea bx, PZSTable
	xlat						; Fetch Sign, Zero & Parity
	or dl, al
divs8End:
	mov [es:expectedFlags], dx
	pop dx
	pop cx
	pop bx
	ret

divs8Zero:
	cmp ax, 0x8000
	jnz divs8ZeroCnt
	mov ax, 0x0081
	mov [es:expectedResult1], ax
	jmp divs8Done
divs8ZeroCnt:
	cmp ax, 0
	jns .enum8Pos
	neg ax
.enum8Pos:
	test ax, 0x0FF0
	jz divs8ErrZ
	jmp divs8ErrNZ
divs8ErrCnt:
	shr ax, 4
	shr bx, 7
	mov cx, ax

	sub cx, bx
	shl bx, 3
	sub cx, bx
	jz divs8ErrZ
	cmp cx, 0x0700
	jz divs8ErrZ

	shr bx, 2
	sub cx, bx
	jz divs8ErrZ
	cmp cx, 0x0500
	jz divs8ErrZ

	sub cx, bx
	jz divs8ErrZ
	cmp cx, 0x0300
	jz divs8ErrZ

	sub cx, bx
	jz divs8ErrZ
	cmp cx, 0x0100
	jz divs8ErrZ
divs8ErrNZ:
	mov dx, 0xF202				; Expected flags
	jmp divs8ErrCnt2
divs8ErrZ:
	mov dx, 0xF242				; Expected flags
divs8ErrCnt2:
	mov byte [es:expectedException], 1
	call getLFSR1Value
	and al, 0x10
	imul al						; Set magical C & V flags depending on al
	jnc divs8End
	or dx, 0x0801				; Carry & Overflow
	jmp divs8End

;-----------------------------------------------------------------------------
; Fetch values for all longword/word divisions.
;-----------------------------------------------------------------------------
fetchDiv16Values:
	test cx,0xFFF0
	jz useTableValues
	call getLFSR1Value
	mov [es:inputVal1], ax
	call getLFSR3Value
	mov [es:inputVal2], ax
	mov [es:inputVal3], dx
	ret
useTableValues:
	mov bx, cx
	add bx, bx
	mov ax, [ds:div16Table0,bx]
	mov [es:inputVal1], ax
	mov ax, [ds:div16Table1,bx]
	mov [es:inputVal2], ax
	mov ax, [ds:div16Table2,bx]
	mov [es:inputVal3], ax
	ret

	mov ax, 0
	mov [es:inputVal1], ax
	mov dx, 0x8000
	mov [es:inputVal2], ax
	mov [es:inputVal3], dx
	ret
;-----------------------------------------------------------------------------
; Test unsigned division of all longword/word values.
;-----------------------------------------------------------------------------
testDivu16:
	mov si, testingDivu16Str
	call writeString
	mov si, test32x16InputStr
	call writeString

	mov byte [es:isTesting], 6

	xor cx, cx
testDivu16Loop:
	call fetchDiv16Values
	call calcDivu16Result
	call testDivu16Single
	xor al, 0
	jnz stopDivu16Test
continueDivu16:
	loop testDivu16Loop
	jmp endTestWriteOk

stopDivu16Test:
	call checkKeyInput
	xor al, 0
	jnz continueDivu16
	ret

;-----------------------------------------------------------------------------
testDivu16Single:
	push bx
	push cx
	push dx

	mov byte [es:testedException], 0
	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, [es:inputVal3]
	popf
	div bx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divu16Failed
	mov bx, [es:expectedResult2]
	xor dx, bx
	jnz divu16Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divu16Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divu16Failed

	mov byte [es:testedException], 0
	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov cx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, [es:inputVal3]
	popf
	div cx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divu16Failed
	mov bx, [es:expectedResult2]
	xor dx, bx
	jnz divu16Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divu16Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divu16Failed

	pop dx
	pop cx
	pop bx
	xor ax, ax
	ret

divu16Failed:
	call printFailedResult32
	pop dx
	pop cx
	pop bx
	mov ax, 1
	ret

;-----------------------------------------------------------------------------
calcDivu16Result:
	push bx
	push cx
	push dx

	mov bx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, [es:inputVal3]
	cmp dx, bx
	jnc divu16Error
	mov si, bx
	shl si, 15
	shr bx, 1
	mov cx, 16
divu16Loop:
	sub ax, si
	sbb dx, bx
	jc divu16NoBit
	add ax, ax
	adc dx, dx
	or ax, 1
	loop divu16Loop
	jmp divu16SetRes
divu16NoBit:
	add ax, si
	adc dx, bx
	add ax, ax
	adc dx, dx
	loop divu16Loop

divu16SetRes:
	mov cx, 0xF202				; Expected flags
	mov byte [es:expectedException], 0
	cmp dx, 0
	jnz divu16Done
	test al, 1
	jz divu16Done
divu16SetZ:
	or cl, 0x40
divu16Done:
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], dx
	call getLFSR1Value
	and ax, 0x1000
	imul ax						; Set magical C & V flags depending on ax
	jnc .divu16NoCV
	or cx, 0x0801				; Carry & Overflow
.divu16NoCV:
	mov [es:expectedFlags], cx
	pop dx
	pop cx
	pop bx
	ret

divu16Error:
	mov cx, 0xF202				; Expected flags
	mov byte [es:expectedException], 1
	neg bx
	jz divu16Zero
	push ax
	push cx
	push dx
	and ah, 0xC0
	mov al, bl
	shl al, 6
	shr bx, 2
	add ah, al
	adc dx, bx
	mov ch, dh
	or ch, dl
	or ch, ah
	jz divu16GoZ
	add ah, al
	adc dx, bx
	add ah, al
	jnz divu16NoZ
	adc dx, bx
	jz divu16GoZ
divu16NoZ:
	pop dx
	pop cx
	pop ax
	jmp divu16Done
divu16GoZ:
	pop dx
	pop cx
	pop ax
	jmp divu16SetZ
divu16Zero:
	test dx, 0x3FFF
	jnz divu16Done
	test ah, 0xC0
	jz divu16SetZ
	jmp divu16Done

;-----------------------------------------------------------------------------
; Test signed division of all longword/word values.
;-----------------------------------------------------------------------------
testDivs16:
	mov si, testingDivs16Str
	call writeString
	mov si, test32x16InputStr
	call writeString

	mov byte [es:isTesting], 6

	xor cx, cx
testDivs16Loop:
	call fetchDiv16Values
	call calcDivs16Result
	call testDivs16Single
	xor al, 0
	jnz stopDivs16Test
continueDivs16:
	loop testDivs16Loop
	jmp endTestWriteOk

stopDivs16Test:
	call checkKeyInput
	xor al, 0
	jnz continueDivs16
	ret

;-----------------------------------------------------------------------------
testDivs16Single:
	push bx
	push cx
	push dx

	mov byte [es:testedException], 0
	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov bx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, [es:inputVal3]
	popf
	idiv bx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divs16Failed
	mov bx, [es:expectedResult2]
	xor dx, bx
	jnz divs16Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divs16Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divs16Failed

	mov byte [es:testedException], 0
	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov cx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, [es:inputVal3]
	popf
	idiv cx
	pushf

	mov [es:testedResult1], ax
	mov [es:testedResult2], dx
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz divs16Failed
	mov bx, [es:expectedResult2]
	xor dx, bx
	jnz divs16Failed
	mov al, [es:testedException]
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz divs16Failed
	mov bl, [es:expectedException]
	xor al, bl
	jnz divs16Failed

	pop dx
	pop cx
	pop bx
	xor ax, ax
	ret

divs16Failed:
	call printFailedResult32
	pop dx
	pop cx
	pop bx
	mov ax, 1
	ret

;-----------------------------------------------------------------------------
calcDivs16Result:
	push bx
	push cx
	push dx

	mov bx, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, [es:inputVal3]
	mov ch, dh
	sar cx, 8
	xor ch, bh
	mov di, cx
	cmp bx, 0
	jz divs16Zero
	jns .den16Pos
	neg bx
.den16Pos:
	cmp dx, 0
	jns .enum16Pos
	neg dx
	neg ax
	sbb dx, 0
.enum16Pos:
	mov si, bx
	shl si, 15
	shr bx, 1
	mov bp, ax
	mov cx, dx
	sub bp, si
	sbb cx, bx
	jnc divs16Error
	mov cx, 16
divs16Loop:
	sub ax, si
	sbb dx, bx
	jc divs16NoBit
	add ax, ax
	adc dx, dx
	or ax, 1
	loop divs16Loop
	jmp divs16SetRes
divs16NoBit:
	add ax, si
	adc dx, bx
	add ax, ax
	adc dx, dx
	loop divs16Loop

divs16SetRes:
	mov cx, di
	cmp ch, 0
	jns result16Pos
	neg ax
result16Pos:
	cmp cl, 0
	jns rest16Pos
	neg dx
rest16Pos:
	mov cx, 0xF202				; Expected flags
	mov byte [es:expectedException], 0
	cmp dx, 0
	jnz divs16Done
	test al, 1
	jz divs16Done
divs16SetZ:
	or cl, 0x40
divs16Done:
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], dx
divs16End:
	call getLFSR2Value
	and ax, 0x1000
	imul ax						; Set magical C & V flags depending on ax
	jnc .divs16NoCV
	or cx, 0x0801				; Carry & Overflow
.divs16NoCV:

	mov [es:expectedFlags], cx
	pop dx
	pop cx
	pop bx
	ret

divs16Zero:
	cmp dx, 0x8000
	jnz .divs16ZeroCnt
	cmp ax, 0x0000
	jnz .divs16ZeroCnt
	mov ax, 0x8001
	xor dx, dx
	jmp rest16Pos
.divs16ZeroCnt:
	mov bx, dx
	mov cx, ax
	cmp dx, 0
	jns .enum16Pos
	neg bx
	neg cx
	sbb bx, 0
.enum16Pos:
	shl bx, 4
	shr cx, 12
	or bx, cx
	mov cx, 0xF202				; Expected flags
	cmp bx, 0x0000
	jz divs16SetZ
	jmp divs16Done

divs16Error:
	mov byte [es:expectedException], 1
	mov cx, [es:inputVal2]
	mov [es:expectedResult1], cx
	mov cx, [es:inputVal3]
	mov [es:expectedResult2], cx
	shr si, 15
	shl bx, 1
	or bx, si
	and ax, 0xF000
	mov si, ax
	mov di, dx

	mov ax, 0x9000
	mul bx
	cmp si, ax
	jnz .div16Not9
	cmp di, dx
	jz .d16Zero
	sub dx, 0x9000
	cmp di, dx
	jz .d16Zero
.div16Not9:

	mov ax, 0xB000
	mul bx
	cmp si, ax
	jnz .div16NotB
	cmp di, dx
	jz .d16Zero
	sub dx, 0xB000
	cmp di, dx
	jz .d16Zero
.div16NotB:

	mov ax, 0xD000
	mul bx
	cmp si, ax
	jnz .div16NotD
	cmp di, dx
	jz .d16Zero
	sub dx, 0xD000
	cmp di, dx
	jz .d16Zero
.div16NotD:

	mov ax, 0xF000
	mul bx
	cmp si, ax
	jnz .div16NotF
	cmp di, dx
	jz .d16Zero
	sub dx, 0xF000
	cmp di, dx
	jz .d16Zero
.div16NotF:

.d16NotZero:
	mov cx, 0xF202				; Expected flags (Not Zero)
	jmp divs16End
.d16Zero:
	mov cx, 0xF242				; Expected flags (Zero)
	jmp divs16End

;-----------------------------------------------------------------------------
; Test unsigned division of all byte/byte values.
;-----------------------------------------------------------------------------
testAam:
	mov si, testingAamStr
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1
	mov byte [es:selfModifyingCode], 0xD4	; AAM
	mov byte [es:selfModifyingCode+2], 0xCB	; RETF

	xor cx, cx
testAamLoop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcAamResult
	call testAamSingle
	xor al, 0
	jnz stopAamTest
continueAam:
	inc cx
	jnz testAamLoop
	jmp endTestWriteOk

stopAamTest:
	call checkKeyInput
	xor al, 0
	jnz continueAam
	ret
;-----------------------------------------------------------------------------
testAamSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	push ax
	mov [es:inputFlags], ax

	mov byte [es:testedException], 0
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	mov ah, al
	xor ah, 0xa5
	mov [es:selfModifyingCode+1], bl	; dividend

	popf
	call 0x0000:selfModifyingCode
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aamFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz aamFailed
	mov al, [es:testedException]
	mov bl, [es:expectedException]
	xor al, bl
	jnz aamFailed

	pushf
	pop ax
	or ax, 0x78FF
	push ax
	mov [es:inputFlags], ax

	mov byte [es:testedException], 0
	mov al, [es:inputVal2]
	mov ah, al
	xor ah, 0xa5
	popf
	call 0x0000:selfModifyingCode
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aamFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz aamFailed
	mov al, [es:testedException]
	mov bl, [es:expectedException]
	xor al, bl
	jnz aamFailed

	xor ax, ax
	pop cx
	pop bx
	ret

aamFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAamResult:
	push bx
	push dx

	mov byte [es:expectedException], 0
	mov bl, [es:inputVal1]
	mov al, [es:inputVal2]
	mov ah, al
	xor ah, 0xa5
	mov [es:expectedResult1], ax
	xor bl, 0
	jz aamError
	xor ah, ah
aamLoop:
	inc ah
	sub al, bl
	jnc aamLoop

aamSetRes:
	dec ah
	add al, bl
	mov [es:expectedResult1], ax
	mov dx, 0xF202				; Expected flags
	lea bx, PZSTable
	xlat				; Fetch Sign, Zero & Parity
	or dl, al
aamDone:
	mov [es:expectedFlags], dx
	pop dx
	pop bx
	ret

aamError:
	mov dx, 0xF202				; Expected flags
	test al, 0xc0
	jnz aamErrNoZ
	or dl, 0x40			; Zero flag
aamErrNoZ:
	call getLFSR1Value
	and al, 0x10
	mul al						; Set magical C & V flags depending on al
	jnc aamNoCV
	or dx, 0x0801				; Carry & Overflow
aamNoCV:
	mov byte [es:expectedException], 1
	jmp aamDone

;-----------------------------------------------------------------------------
; Test Decimal Adjust after Addition of all byte values & AC + CY.
;-----------------------------------------------------------------------------
testDaa:
	mov si, testingDaaStr
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testDaaLoop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcDaaResult
	call testDaaSingle
	xor al, 0
	jnz stopDaaTest
continueDaa:
	inc cx
	cmp cx, 0x400
	jnz testDaaLoop
	jmp endTestWriteOk

stopDaaTest:
	call checkKeyInput
	xor al, 0
	jnz continueDaa
	ret

;-----------------------------------------------------------------------------
testDaaSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputVal2]
	test bl, 1
	jz daaTestNoCY
	or al, 0x01
daaTestNoCY:
	test bl, 2
	jz daaTestNoAC
	or al, 0x10
daaTestNoAC:
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov ah, al
	xor ah, 0xa5

	popf
	daa
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz daaFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz daaFailed

	pushf
	pop ax
	xor al, al
	or ax, 0x78EE
	mov bl, [es:inputVal2]
	test bl, 1
	jz daaTest2NoCY
	or al, 0x01
daaTest2NoCY:
	test bl, 2
	jz daaTest2NoAC
	or al, 0x10
daaTest2NoAC:
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov ah, al
	xor ah, 0xa5
	popf
	daa
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz daaFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz daaFailed

	xor ax, ax
	pop cx
	pop bx
	ret

daaFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcDaaResult:
	push bx
	push dx

	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	mov ah, al
	mov bh, al
	shl bh, 4

	cmp al, 0x9A
	jc daaNoCY
	or bl, 1
daaNoCY:
	test bl, 1
	jz daaNoHighAdd
	add al, 0x60
daaNoHighAdd:
	cmp bh, 0xA0
	jc daaNoAC
	or bl, 2
daaNoAC:
	test bl, 2
	jz daaNoLowAdd
	add al, 0x06
daaNoLowAdd:
daaSetRes:
	mov dx, 0xF202				; Expected flags
	test bl, 1
	jz daaSkipCY
	or dl, 0x01
daaSkipCY:
	test bl, 2
	jz daaSkipAC
	or dl, 0x10
daaSkipAC:
	cmp al, ah
	jno daaSkipOV
	or dx, 0x800
daaSkipOV:
	xor ah, 0xA5
	mov [es:expectedResult1], ax
	lea bx, PZSTable
	xlat				; Fetch Sign, Zero & Parity
	or dl, al
	mov [es:expectedFlags], dx
	pop dx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test Decimal Adjust after Subtraction of all byte values & AC + CY.
;-----------------------------------------------------------------------------
testDas:
	mov si, testingDasStr
	call writeString
	mov si, test8x8InputStr
	call writeString

	mov byte [es:isTesting], 1

	xor cx, cx
testDasLoop:
	mov [es:inputVal1], cl
	mov [es:inputVal2], ch
	call calcDasResult
	call testDasSingle
	xor al, 0
	jnz stopDasTest
continueDas:
	inc cx
	cmp cx, 0x400
	jnz testDasLoop
	jmp endTestWriteOk

stopDasTest:
	call checkKeyInput
	xor al, 0
	jnz continueDas
	ret

;-----------------------------------------------------------------------------
testDasSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputVal2]
	test bl, 1
	jz dasTestNoCY
	or al, 0x01
dasTestNoCY:
	test bl, 2
	jz dasTestNoAC
	or al, 0x10
dasTestNoAC:
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov ah, al
	xor ah, 0xA5

	popf
	das
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz dasFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz dasFailed

	pushf
	pop ax
	xor al, al
	or ax, 0x78EE
	mov bl, [es:inputVal2]
	test bl, 1
	jz dasTest2NoCY
	or al, 0x01
dasTest2NoCY:
	test bl, 2
	jz dasTest2NoAC
	or al, 0x10
dasTest2NoAC:
	push ax
	mov [es:inputFlags], ax

	mov al, [es:inputVal1]
	mov ah, al
	xor ah, 0xA5
	popf
	das
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz dasFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz dasFailed

	xor ax, ax
	pop cx
	pop bx
	ret

dasFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcDasResult:
	push bx
	push dx

	mov al, [es:inputVal1]
	mov bl, [es:inputVal2]
	mov ah, al
	mov bh, al
	shl bh, 4

	cmp al, 0x9A
	jc dasNoCY
	or bl, 1
dasNoCY:
	test bl, 1
	jz dasNoHighSub
	sub al, 0x60
dasNoHighSub:
	cmp bh, 0xA0
	jc dasNoAC
	or bl, 2
dasNoAC:
	test bl, 2
	jz dasNoLowSub
	sub al, 0x06
dasNoLowSub:
dasSetRes:
	mov dx, 0xF202				; Expected flags
	test bl, 1
	jz dasSkipCY
	or dl, 0x01
dasSkipCY:
	test bl, 2
	jz dasSkipAC
	or dl, 0x10
dasSkipAC:
	cmp al, ah
	jno dasSkipOV
	or dx, 0x800
dasSkipOV:
	xor ah, 0xA5
	mov [es:expectedResult1], ax
	lea bx, PZSTable
	xlat				; Fetch Sign, Zero & Parity
	or dl, al
	mov [es:expectedFlags], dx
	pop dx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ASCII Adjust After Addition of all word values & AC.
;-----------------------------------------------------------------------------
testAaa:
	mov si, testingAaaStr
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2
	xor bl, bl

testAaaLoop:
	mov [es:inputVal1], bl
	xor cx, cx
testAaaLoop2:
	mov [es:inputVal2], cx
	call calcAaaResult
	call testAaaSingle
	xor al, 0
	jnz stopAaaTest
continueAaa:
	inc cx
	jnz testAaaLoop2
	mov bl, [es:inputVal1]
	inc bl
	cmp bl, 2
	jnz testAaaLoop
	jmp endTestWriteOk

stopAaaTest:
	call checkKeyInput
	xor al, 0
	jnz continueAaa
	ret

;-----------------------------------------------------------------------------
testAaaSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputVal1]
	test bl, 1
	jz aaaTestNoAC
	or al, 0x10
aaaTestNoAC:
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal2]
	popf
	aaa
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aaaFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz aaaFailed

	pushf
	pop ax
	xor al, al
	or ax, 0x78EF
	mov bl, [es:inputVal1]
	test bl, 1
	jz aaaTest2NoAC
	or al, 0x10
aaaTest2NoAC:
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal2]
	popf
	aaa
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aaaFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz aaaFailed

	xor ax, ax
	pop cx
	pop bx
	ret

aaaFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAaaResult:
	push bx
	push dx

	mov bl, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, 0xF206				; Expected flags

	and al, 0x0F
	cmp al, 0x0A
	jc aaaNoCY
	or bl, 1
aaaNoCY:
	test bl, 1
	jz aaaSkipCY
	add al, 0x06
	inc ah
	and al, 0x0F
	or dl, 0x51
	jmp aaaSetRes
aaaSkipCY:
	or dl, 0x80
aaaSetRes:
	mov [es:expectedResult1], ax
	mov [es:expectedFlags], dx
	pop dx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test ASCII Adjust After Subtraction of all word values & AC.
;-----------------------------------------------------------------------------
testAas:
	mov si, testingAasStr
	call writeString
	mov si, test16x8InputStr
	call writeString

	mov byte [es:isTesting], 2
	xor bl, bl

testAasLoop:
	mov [es:inputVal1], bl
	xor cx, cx
testAasLoop2:
	mov [es:inputVal2], cx
	call calcAasResult
	call testAasSingle
	xor al, 0
	jnz stopAasTest
continueAas:
	inc cx
	jnz testAasLoop2
	mov bl, [es:inputVal1]
	inc bl
	cmp bl, 2
	jnz testAasLoop
	jmp endTestWriteOk

stopAasTest:
	call checkKeyInput
	xor al, 0
	jnz continueAas
	ret

;-----------------------------------------------------------------------------
testAasSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bl, [es:inputVal1]
	test bl, 1
	jz aasTestNoAC
	or al, 0x10
aasTestNoAC:
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal2]
	popf
	aas
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aasFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz aasFailed

	pushf
	pop ax
	xor al, al
	or ax, 0x78EF
	mov bl, [es:inputVal1]
	test bl, 1
	jz aasTest2NoAC
	or al, 0x10
aasTest2NoAC:
	push ax
	mov [es:inputFlags], ax

	mov ax, [es:inputVal2]
	popf
	aas
	pushf

	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz aasFailed
	mov bx, [es:expectedFlags]
	xor cx, bx
	jnz aasFailed

	xor ax, ax
	pop cx
	pop bx
	ret

aasFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcAasResult:
	push bx
	push dx

	mov bl, [es:inputVal1]
	mov ax, [es:inputVal2]
	mov dx, 0xf206				; Expected flags

	and al, 0x0F
	cmp al, 0x0A
	jc aasNoCY
	or bl, 1
aasNoCY:
	test bl, 1
	jz aasSkipCY
	sub al, 0x06
	dec ah
	and al, 0x0F
	or dl, 0x51
	jmp aasSetRes
aasSkipCY:
	or dl, 0x80
aasSetRes:
	mov [es:expectedResult1], ax
	mov [es:expectedFlags], dx
	pop dx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test all conditional JMP/BRA with all flags.
;-----------------------------------------------------------------------------
testJmp:
	mov si, testingJmpStr
	call writeString
	mov si, test16InputStr
	call writeString

	mov byte [es:isTesting], 2

	xor cx, cx
testJmpLoop:
	mov [es:inputVal1], cx
	call calcJmpFlags
	call testJmpSingle
	xor al, 0
	jnz stopJmpTest
continueJmp:
	inc cx
	cmp ch, 0x04
	jnz testJmpLoop
	jmp endTestWriteOk

stopJmpTest:
	call checkKeyInput
	xor al, 0
	jnz continueJmp
	ret

;-----------------------------------------------------------------------------
testJmpSingle:
	push bx
	push cx

	pushf
	pop ax
	and ax, 0x8700
	mov bx, [es:inputFlags]
	or ax, bx
	push ax					; Push flags for test.
	mov bx, [es:inputVal1]
	shr bx, 6
	cmp bl, 0
	jz jmpTestJo
	cmp bl, 1
	jz jmpTestJno
	cmp bl, 2
	jz jmpTestJb
	cmp bl, 3
	jz jmpTestJnb
	cmp bl, 4
	jz jmpTestJz
	cmp bl, 5
	jz jmpTestJnz
	cmp bl, 6
	jz jmpTestJbe
	cmp bl, 7
	jz jmpTestJnbe
	cmp bl, 8
	jz jmpTestJs
	cmp bl, 9
	jz jmpTestJns
	cmp bl, 10
	jz jmpTestJp
	cmp bl, 11
	jz jmpTestJnp
	cmp bl, 12
	jz jmpTestJl
	cmp bl, 13
	jz jmpTestJnl
	cmp bl, 14
	jz jmpTestJle
	jmp jmpTestJnle

;-------------------------------------
jmpTestJo:
	test ah, 0x08
	jz jmpTestJoNoO
	popf
	jo jmpJoOk
jmpJoFailed:
	mov si, joFailedStr
	jmp jmpFailed
jmpTestJoNoO:
	popf
	jo jmpJoFailed
jmpJoOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJno:
	test ah, 0x08
	jnz jmpTestJnoO
	popf
	jno jmpJnoOk
jmpJnoFailed:
	mov si, jnoFailedStr
	jmp jmpFailed
jmpTestJnoO:
	popf
	jno jmpJnoFailed
jmpJnoOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJb:
	test al, 0x01
	jz jmpTestJbNoC
	popf
	jb jmpJbOk
jmpJbFailed:
	mov si, jbFailedStr
	jmp jmpFailed
jmpTestJbNoC:
	popf
	jb jmpJbFailed
jmpJbOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJnb:
	test al, 0x01
	jnz jmpTestJnbC
	popf
	jnb jmpJnbOk
jmpJnbFailed:
	mov si, jnbFailedStr
	jmp jmpFailed
jmpTestJnbC:
	popf
	jnb jmpJnbFailed
jmpJnbOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJz:
	test al, 0x40
	jz jmpTestJzNoZ
	popf
	jz jmpJzOk
jmpJzFailed:
	mov si, jzFailedStr
	jmp jmpFailed
jmpTestJzNoZ:
	popf
	jz jmpJzFailed
jmpJzOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJnz:
	test al, 0x40
	jnz jmpTestJnzZ
	popf
	jnz jmpJnzOk
jmpJnzFailed:
	mov si, jnzFailedStr
	jmp jmpFailed
jmpTestJnzZ:
	popf
	jnz jmpJnzFailed
jmpJnzOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJbe:
	test al, 0x41
	jz jmpTestJbeNoZ
	popf
	jbe jmpJbeOk
jmpJbeFailed:
	mov si, jbeFailedStr
	jmp jmpFailed
jmpTestJbeNoZ:
	popf
	jbe jmpJbeFailed
jmpJbeOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJnbe:
	test al, 0x41
	jnz jmpTestJnbeZ
	popf
	jnbe jmpJnbeOk
jmpJnbeFailed:
	mov si, jnbeFailedStr
	jmp jmpFailed
jmpTestJnbeZ:
	popf
	jnbe jmpJnbeFailed
jmpJnbeOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJs:
	test al, 0x80
	jz jmpTestJsNoS
	popf
	js jmpJsOk
jmpJsFailed:
	mov si, jsFailedStr
	jmp jmpFailed
jmpTestJsNoS:
	popf
	js jmpJsFailed
jmpJsOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJns:
	test al, 0x80
	jnz jmpTestJnsS
	popf
	jns jmpJnsOk
jmpJnsFailed:
	mov si, jnsFailedStr
	jmp jmpFailed
jmpTestJnsS:
	popf
	jns jmpJnsFailed
jmpJnsOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJp:
	test al, 0x04
	jz jmpTestJpNoP
	popf
	jp jmpJpOk
jmpJpFailed:
	mov si, jpFailedStr
	jmp jmpFailed
jmpTestJpNoP:
	popf
	jp jmpJpFailed
jmpJpOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJnp:
	test al, 0x04
	jnz jmpTestJnpP
	popf
	jnp jmpJnpOk
jmpJnpFailed:
	mov si, jnpFailedStr
	jmp jmpFailed
jmpTestJnpP:
	popf
	jnp jmpJnpFailed
jmpJnpOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJl:
	and ax, 0x880
	jz jmpTestJlZ
	xor ax, 0x880
	jz jmpTestJlZ
	popf
	jl jmpJlOk
jmpJlFailed:
	mov si, jlFailedStr
	jmp jmpFailed
jmpTestJlZ:
	popf
	jl jmpJlFailed
jmpJlOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJnl:
	and ax, 0x880
	jz jmpTestJnlNoL
	xor ax, 0x880
	jz jmpTestJnlNoL
	popf
	jnl jmpJnlFailed
jmpJnlOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
jmpTestJnlNoL:
	popf
	jnl jmpJnlOk
jmpJnlFailed:
	mov si, jnlFailedStr
	jmp jmpFailed
;-------------------------------------
jmpTestJle:
	and ax, 0x8C0
	jz jmpTestJleNoLe
	xor ax, 0x880
	jz jmpTestJleNoLe
	popf
	jle jmpJleOk
jmpJleFailed:
	mov si, jleFailedStr
	jmp jmpFailed
jmpTestJleNoLe:
	popf
	jle jmpJleFailed
jmpJleOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
;-------------------------------------
jmpTestJnle:
	and ax, 0x8C0
	jz jmpTestJnleNoLe
	xor ax, 0x880
	jz jmpTestJnleNoLe
	popf
	jnle jmpJnleFailed
jmpJnleOk:
	pushf
	pop cx
	mov [es:testedFlags], cx
	mov bx, [es:expectedFlags]
	xor cx, bx
	jz jmpExit
jmpTestJnleNoLe:
	popf
	jnle jmpJnleOk
jmpJnleFailed:
	mov si, jnleFailedStr
	jmp jmpFailed

;-------------------------------------
jmpFailed:
	hlt						; Wait for VBlank
	mov byte [es:isTesting], 0
	mov al, 10
	int 0x10
	call writeString
	mov ax, 1
	pop cx
	pop bx
	ret
;-------------------------------------
jmpExit:
	xor ax, ax
	pop cx
	pop bx
	ret

;-----------------------------------------------------------------------------
calcJmpFlags:
	push bx

	xor ax, ax
	mov bl, [es:inputVal1]

	mov al, bl
	and al, 0x01		; Carry

	test bl, 0x02		; Parity
	jz jmpNoP
	or al, 0x04
jmpNoP:
	test bl, 0x04		; Aux Carry
	jz jmpNoAC
	or al, 0x10
jmpNoAC:
	test bl, 0x08		; Zero
	jz jmpNoZ
	or al, 0x40
jmpNoZ:
	test bl, 0x10		; Sign
	jz jmpNoS
	or al, 0x80
jmpNoS:
	test bl, 0x20		; Overflow
	jz jmpNoV
	or ah, 0x08
jmpNoV:
	or ax, 0xf202		; Expected flags
	mov [es:inputFlags], ax
	mov [es:expectedFlags], ax
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test pushing/popping to/from stack.
;-----------------------------------------------------------------------------
testStack:
	mov si, testingStackStr
	call writeString

stackPushSp:
	mov ax, sp
	mov [es:inputVal1], ax
	sub ax, 2
	mov [es:expectedResult1], ax
	push sp				; Save SP on stack to look at
	pop bx				; Get SP saved on stack
	mov [es:testedResult1], bx
	xor bx, ax
	jz stackPopSp

	mov si, testPushSPStr
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz stackFailed

stackPopSp:
	mov ax, sp
	mov bx, ax
	mov [es:expectedResult1], bx
	mov [es:inputVal1], bx
	push bx				; Save BX on stack to look at
	pop sp				; Get SP saved on stack
	mov cx, sp
	mov sp, ax
	mov [es:testedResult1], cx
	xor bx, cx
	jz stackPusha

	mov si, testPopSPStr
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz stackFailed

stackPusha:
	mov cx, sp
	mov [es:inputVal1], cx
	mov [es:expectedResult1], cx
	mov ax, 0xCAFE
	mov bx, 0xBABE
	mov cx, 0x5AB0
	mov dx, 0x7A6E
	mov bp, 0x0123
	mov si, 0x4567
	mov di, 0x89AB
	pusha
	pop ax				; DI / IY
	xor ax, di
	jnz stackPushaFailed
	pop ax				; SI / IX
	xor ax, si
	jnz stackPushaFailed
	pop ax				; BP
	xor ax, bp
	jnz stackPushaFailed
	pop bp				; SP
	pop ax				; BX / BW
	xor ax, bx
	jnz stackPushaFailed
	pop ax				; DX / DW
	xor ax, dx
	jnz stackPushaFailed
	pop ax				; CX / CW
	xor ax, cx
	jnz stackPushaFailed
	pop ax				; AX / AW
	xor ax, 0xCAFE
	jnz stackPushaFailed
	mov [es:testedResult1], bp
	mov cx, [es:expectedResult1]
	xor cx, bp
	jz stackPopa

stackPushaFailed:
	mov sp, cx
	mov si, testPushaStr
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz stackFailed

stackPopa:
	mov cx, sp
	mov [es:expectedResult1], cx
	sub cx, 120
	mov [es:inputVal1], cx
	mov ax, 0x89AB
	push ax				; AX / AW
	mov ax, 0x4567
	push ax				; CX / CW
	mov ax, 0x0123
	push ax				; DX / DW
	mov ax, 0x7A6E
	push ax				; BX / BW
	push cx				; SP
	mov ax, 0x5AB0
	push ax				; BP
	mov ax, 0xBABE
	push ax				; SI / IX
	mov ax, 0xCAFE
	push ax				; DI / IY
	popa
	xor di, 0xCAFE
	jnz stackPopaFailed
	xor si, 0xBABE
	jnz stackPopaFailed
	xor bp, 0x5AB0
	jnz stackPopaFailed
	xor bx, 0x7A6E
	jnz stackPopaFailed
	xor dx, 0x0123
	jnz stackPopaFailed
	xor cx, 0x4567
	jnz stackPopaFailed
	xor ax, 0x89AB
	jnz stackPopaFailed

	mov bx, sp
	mov [es:testedResult1], bx
	mov cx, [es:expectedResult1]
	mov sp, cx
	xor bx, cx
	jz stackEnter

stackPopaFailed:
	mov si, testPopaStr
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz stackFailed

stackEnter:
	mov [es:inputVal1], bp
	mov [es:inputVal2], sp
	mov ax, sp
	sub ax, 2
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], ax
	enter 0, 0
	mov [es:testedResult1], bp
	mov [es:testedResult2], sp
	mov cx, sp
	mov sp, [es:inputVal2]
	mov bx, ax
	xor ax, bp
	jnz stackEnterFailed
	xor bx, cx
	jnz stackEnterFailed

	mov [es:inputVal1], bp
	mov [es:inputVal2], sp
	mov ax, sp
	sub ax, 2
	mov [es:expectedResult1], ax
	sub ax, 2
	mov [es:expectedResult2], ax
	enter 0, 1
	mov [es:testedResult1], bp
	mov [es:testedResult2], sp
	mov cx, sp
	mov sp, [es:inputVal2]
	mov ax, [es:expectedResult1]
	xor ax, bp
	jnz stackEnterFailed
	mov bx, [es:expectedResult2]
	xor bx, cx
	jnz stackEnterFailed

	mov si, prepareData
	mov di, selfModifyingCode
	movsw
	movsw
	mov bp, di

	mov [es:inputVal1], bp
	mov [es:inputVal2], sp
	mov ax, sp
	sub ax, 2
	mov [es:expectedResult1], ax
	sub ax, 8
	mov [es:expectedResult2], ax
	enter 2, 3
	mov [es:testedResult1], bp
	mov [es:testedResult2], sp
	mov cx, sp
	pop ax						; Just increase SP
	pop dx
	pop si
	pop di
	mov sp, [es:inputVal2]
	mov ax, [es:expectedResult1]
	xor ax, bp
	jnz stackEnterFailed
	mov ax, [es:expectedResult2]
	xor ax, cx
	jnz stackEnterFailed
	xor dx, bp
	jnz stackEnterFailed
	xor si, 0xF0AB
	jnz stackEnterFailed
	xor di, 0x570D
	jnz stackEnterFailed
	jmp stackLeave

stackEnterFailed:
	mov si, testEnterStr
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz stackFailed

stackLeave:
	mov bx, sp
	mov ax, 0xCA73
	push ax
	mov bp, sp
	mov sp, 0x1000
	leave
	mov cx, sp
	mov sp, bx
	xor cx, bx
	jnz stackLeaveFailed
	xor ax, bp
	jnz stackLeaveFailed
	jmp stackOk

stackLeaveFailed:
	mov si, testLeaveStr
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz stackFailed

stackOk:
	jmp writeTestOk

stackFailed:
	mov si, failedStr
	call writeString
	mov ax, 1
	ret

;-----------------------------------------------------------------------------
; Test BOUND/CHKIND
;-----------------------------------------------------------------------------
testBound:
	mov si, testingBoundStr
	call writeString
	mov si, test16x16InputStr
	call writeString

	mov byte [es:isTesting], 3

	xor cx, cx
	mov [es:expectedResult1], cx
	mov [es:testedResult1], cx
	mov [es:inputVal3], cx ; AX
	mov [es:inputVal2], cx ; Bound low
	mov [es:inputVal1], cx ; Bound high
testBoundLoop:
	call calcBoundResult
	call testBoundSingle
	xor al, 0
	jnz stopBoundTest
continueBound:
;	call getLFSR1Value
	mov ax, cx
	shl ax, 4
	and ax, 0xF000
	mov [es:inputVal1], ax
;	call getLFSR1Value
	mov ax, cx
	shl ax, 8
	and ax, 0xF000
	mov [es:inputVal2], ax
;	call getLFSR2Value
	mov ax, cx
	shl ax, 12
	and ax, 0xF000
	mov [es:inputVal3], ax
	inc cx
	cmp cx, 0x1000
	jnz testBoundLoop

	jmp endTestWriteOk
stopBoundTest:
	call checkKeyInput
	xor al, 0
	jnz continueBound
	ret

;-----------------------------------------------------------------------------
testBoundSingle:
	push bx
	push cx

	mov byte [es:testedException], 0
	mov ax, [es:inputVal3]
	xor si, si
	mov bx, boundLow
	bound ax, [es:si + bx]

	mov al, [es:testedException]
	mov bl, [es:expectedException]
	xor al, bl
	jnz boundFailed

	xor ax, ax
	pop cx
	pop bx
	ret

boundFailed:
	call printFailedResult
	mov ax, 1
	pop cx
	pop bx
	ret
;-----------------------------------------------------------------------------
calcBoundResult:
	push bx
	push dx

	mov ax, [es:inputVal3]
	mov bx, [es:inputVal2]
	mov dx, [es:inputVal1]
	mov [es:inputFlags], ax
	mov [es:boundLow], bx
	mov [es:boundHigh], dx
	cmp ax, bx
	jl outOfBound
	cmp dx, ax
	jl outOfBound
	xor al, al
	jmp boundOk
outOfBound:
	mov al, 5
boundOk:
	mov [es:expectedException], al
	pop dx
	pop bx
	ret

;-----------------------------------------------------------------------------
; Test Break/Trap functionality.
;-----------------------------------------------------------------------------
testTrap:
	mov si, testingTrapStr
	call writeString

	mov byte [es:testedException], 0
	mov byte [es:expectedException], 1
	mov ax, 0x1C
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	pushf
	pop bx
	or bx, 0x0100				; Set Trap flag
	push bx
	popf						; Pop flags with Trap set.
	clc							; Trap will happen after clc.
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz testTrapFailed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jmp writeTestOk

testTrapFailed:
	call printFailedResult
	ret

;-----------------------------------------------------------------------------
; Test undefined opcodes.
;-----------------------------------------------------------------------------
testUndefinedOps:
	mov si, testingUndefinedStr
	call writeString

undefinedOp0x0F:
	mov byte [es:testedException], 0
	mov ax, 0x42
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	push cs
	mov bp, sp
	mov [es:expectedResult2], bp
	clc
	db 0x0F, 0x10, 0xC0			; POP CS / TEST1 al, cl / ADC al, al
	mov [es:testedResult1], ax
	mov [es:testedResult2], sp
	mov bx, sp
	mov sp, bp
	add sp, 2
	xor bx, bp
	jnz undefinedOp0x0FFailed
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x0FFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x63

undefinedOp0x0FFailed:
	mov si, testUndefined0x0FStr
	call handleUndefinedOpFailed


undefinedOp0x63:
	mov byte [es:testedException], 0
	mov ax, 0x39
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
	db 0x63						; ARPL
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x63Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x64

undefinedOp0x63Failed:
	mov si, testUndefined0x63Str
	call handleUndefinedOpFailed


undefinedOp0x64:
	mov byte [es:testedException], 0
	mov ax, 0x6A
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
	db 0x64						; REPNC
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x64Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x65

undefinedOp0x64Failed:
	mov si, testUndefined0x64Str
	call handleUndefinedOpFailed


undefinedOp0x65:
	mov byte [es:testedException], 0
	mov ax, 0x73
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
	db 0x65						; REPC
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x65Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x66

undefinedOp0x65Failed:
	mov si, testUndefined0x65Str
	call handleUndefinedOpFailed


undefinedOp0x66:
	mov byte [es:testedException], 0
	mov ax, 0xD9
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
	db 0x66						; FPO2
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x66Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x67

undefinedOp0x66Failed:
	mov si, testUndefined0x66Str
	call handleUndefinedOpFailed


undefinedOp0x67:
	mov byte [es:testedException], 0
	mov ax, 0x6D
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
	db 0x67						; FPO2
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x67Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8CF8

undefinedOp0x67Failed:
	mov si, testUndefined0x67Str
	call handleUndefinedOpFailed


undefinedOp0x8CF8:
	mov byte [es:testedException], 0
	push ds
	mov bx, 0x1234
	mov ds, bx
	mov ax, 0xFEDC
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	mov [es:expectedResult1], bx
	db 0x8C, 0xF8				; mov ax, sreg DS + 4
	pop ds
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x8CF8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DC8

undefinedOp0x8CF8Failed:
	mov si, testUndefined0x8CF8Str
	call handleUndefinedOpFailed


undefinedOp0x8DC8:
	mov byte [es:testedException], 0
	mov ax, 0x1234
	mov bx, 0x5678
	xor cx, cx
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	mov dx, ax
	add dx, bx
	mov [es:expectedResult1], dx
	db 0x8D, 0xC8				; lea cx, [bx + ax]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DC8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DC9

undefinedOp0x8DC8Failed:
	mov si, testUndefined0x8DC8Str
	call handleUndefinedOpFailed

undefinedOp0x8DC9:
	mov byte [es:testedException], 0
	mov bx, 0x1234
	mov cx, 0x5678
	mov [es:inputVal1], bx
	mov [es:inputVal2], cx
	mov ax, bx
	add ax, cx
	mov [es:expectedResult1], ax
	db 0x8D, 0xC9				; lea cx, [bx + cx]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DC9Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DCA

undefinedOp0x8DC9Failed:
	mov si, testUndefined0x8DC9Str
	call handleUndefinedOpFailed

undefinedOp0x8DCA:
	xor cx, cx
	mov [es:testedException], cl
	mov dx, 0x5678
	mov bp, 0x1234
	mov [es:inputVal1], dx
	mov [es:inputVal2], bp
	mov ax, dx
	add ax, bp
	mov [es:expectedResult1], ax
	db 0x8D, 0xCA				; lea cx, [bp + dx]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DCAFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DCB

undefinedOp0x8DCAFailed:
	mov si, testUndefined0x8DCAStr
	call handleUndefinedOpFailed

undefinedOp0x8DCB:
	xor cx, cx
	mov [es:testedException], cl
	mov bx, 0x1234
	mov bp, 0x5678
	mov [es:inputVal1], bx
	mov [es:inputVal2], bp
	mov ax, bx
	add ax, bp
	mov [es:expectedResult1], ax
	db 0x8D, 0xCB				; lea cx, [bp + bx]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DCBFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DCC

undefinedOp0x8DCBFailed:
	mov si, testUndefined0x8DCBStr
	call handleUndefinedOpFailed

undefinedOp0x8DCC:
	xor cx, cx
	mov [es:testedException], cl
	mov si, 0x5678
	mov [es:inputVal1], sp
	mov [es:inputVal2], si
	mov ax, sp
	add ax, si
	mov [es:expectedResult1], ax
	db 0x8D, 0xCC				; lea cx, [si + sp]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DCCFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DCD

undefinedOp0x8DCCFailed:
	mov si, testUndefined0x8DCCStr
	call handleUndefinedOpFailed

undefinedOp0x8DCD:
	xor cx, cx
	mov [es:testedException], cl
	mov bp, 0x1234
	mov di, 0x5678
	mov [es:inputVal1], bp
	mov [es:inputVal2], di
	mov ax, bp
	add ax, di
	mov [es:expectedResult1], ax
	db 0x8D, 0xCD				; lea cx, [di + bp]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DCDFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DCE

undefinedOp0x8DCDFailed:
	mov si, testUndefined0x8DCDStr
	call handleUndefinedOpFailed

undefinedOp0x8DCE:
	xor cx, cx
	mov [es:testedException], cl
	mov bp, 0x1234
	mov si, 0x5678
	mov [es:inputVal1], bp
	mov [es:inputVal2], si
	mov ax, bp
	add ax, si
	mov [es:expectedResult1], ax
	db 0x8D, 0xCE				; lea cx, [bp + si]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DCEFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8DCF

undefinedOp0x8DCEFailed:
	mov si, testUndefined0x8DCEStr
	call handleUndefinedOpFailed

undefinedOp0x8DCF:
	mov bx, 0x5678
	xor cx, cx
	mov [es:testedException], cl
	mov di, 0x1234
	mov [es:inputVal1], bx
	mov [es:inputVal2], di
	mov ax, bx
	add ax, di
	mov [es:expectedResult1], ax
	db 0x8D, 0xCF				; lea cx, [bx + di]
	mov [es:testedResult1], cx
	mov bx, [es:expectedResult1]
	xor cx, bx
	jnz undefinedOp0x8DCFFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8EF8

undefinedOp0x8DCFFailed:
	mov si, testUndefined0x8DCFStr
	call handleUndefinedOpFailed


undefinedOp0x8EF8:
	mov byte [es:testedException], 0
	push ds
	mov bx, 0x1234
	mov ds, bx
	mov ax, 0xFEDC
	mov [es:inputVal1], bx
	mov [es:inputVal2], ax
	mov [es:expectedResult1], ax
	db 0x8E, 0xF8				; mov sreg DS + 4, ax
	mov ax, ds
	pop ds
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x8EF8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x8FC0

undefinedOp0x8EF8Failed:
	mov si, testUndefined0x8EF8Str
	call handleUndefinedOpFailed


undefinedOp0x8FC0:
	mov byte [es:testedException], 0
	mov bx, 0x1234
	mov ax, 0xFEDC
	mov [es:inputVal1], bx
	mov [es:inputVal2], ax
	mov [es:expectedResult1], bx
	push bx
	db 0x8F, 0xC0				; pop word ax
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x8FC0Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0x9B

undefinedOp0x8FC0Failed:
	mov si, testUndefined0x8FC0Str
	call handleUndefinedOpFailed


undefinedOp0x9B:
	mov byte [es:testedException], 0
	mov ax, 0x71
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
	db 0x9B					; WAIT/POLL
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0x9BFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC0F0

undefinedOp0x9BFailed:
	mov si, testUndefined0x9BStr
	call handleUndefinedOpFailed


undefinedOp0xC0F0:
	mov byte [es:expectedException], 0
	mov ax, 0x101A
	mov [es:inputVal1], ax
	mov bx, ax
	xor bl, bl
	mov [es:expectedResult1], bx
	pushf
	db 0xC0, 0xF0, 0x02				; SAL al, 2
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	pop cx
	mov [es:expectedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC0F0Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xC0F0Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xC1F0

undefinedOp0xC0F0Failed:
	mov si, testUndefined0xC0F0Str
	call handleUndefinedOpFailed

undefinedOp0xC1F0:
	mov byte [es:expectedException], 0
	mov ax, 0x501A
	mov [es:inputVal1], ax
	mov bx, ax
	xor bx, bx
	mov [es:expectedResult1], bx
	pushf
	db 0xC1, 0xF0, 0x03				; SAL ax, 3
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	pop cx
	mov [es:expectedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC1F0Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xC1F0Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xC4D8

undefinedOp0xC1F0Failed:
	mov si, testUndefined0xC1F0Str
	call handleUndefinedOpFailed

undefinedOp0xC4D8:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, prepareData-0x3333	; dw 0xF0AB, 0x570D
	mov cx, 0x1111
	mov dx, 0x2222
	mov bx, 0x3333
	mov bp, 0x4444
	mov si, 0x5555
	mov di, 0x6666
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	push es
	db 0xC4, 0xD8				; les bx, [ds:bx + ax]
	mov dx, es
	pop es
	mov [es:testedResult1], bx
	mov [es:testedResult2], dx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4D8Failed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4D8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4D9

undefinedOp0xC4D8Failed:
	mov si, testUndefined0xC4D8Str
	call handleUndefinedOpFailed

undefinedOp0xC4D9:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, prepareData-0x3333	; dw 0xF0AB, 0x570D
	mov dx, 0x2222
	mov bx, 0x3333
	mov bp, 0x4444
	mov si, 0x5555
	mov di, 0x6666
	mov [es:inputVal1], cx
	mov [es:inputVal2], bx
	push es
	db 0xC4, 0xD9				; les bx, [ds:bx + cx]
	mov dx, es
	pop es
	mov [es:testedResult1], bx
	mov [es:testedResult2], dx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4D9Failed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4D9Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4DA

undefinedOp0xC4D9Failed:
	mov si, testUndefined0xC4D9Str
	call handleUndefinedOpFailed

undefinedOp0xC4DA:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, 0x6666
	mov [es:inputVal1], dx
	mov [es:inputVal2], bp
	push es
	push ds
	mov di, ss
	mov ax, MYSEGMENT
	mov ss, ax
	mov ds, bx
	db 0xC4, 0xDA				; les bx, [ss:bp + dx]
	mov dx, es
	mov ss, di
	pop ds
	pop es
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4DAFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4DAFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4DB

undefinedOp0xC4DAFailed:
	mov si, testUndefined0xC4DAStr
	call handleUndefinedOpFailed

undefinedOp0xC4DB:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov bp, 0x5555
	mov si, 0x6666
	mov [es:inputVal1], bx
	mov [es:inputVal2], bp
	push es
	push ds
	mov di, ss
	mov ax, MYSEGMENT
	mov ss, ax
	mov ds, dx
	db 0xC4, 0xDB				; les bx, [ss:bp + bx]
	mov dx, es
	mov ss, di
	pop ds
	pop es
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4DBFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4DBFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4DC

undefinedOp0xC4DBFailed:
	mov si, testUndefined0xC4DBStr
	call handleUndefinedOpFailed

undefinedOp0xC4DC:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, prepareData-0x7777	; dw 0xF0AB, 0x570D
	push es
	mov di, sp
	mov sp, 0x7777
	mov [es:inputVal1], si
	mov [es:inputVal2], sp
	db 0xC4, 0xDC				; les bx, [ds:si + sp]
	mov dx, es
	mov sp, di
	pop es
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4DCFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4DCFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4DD

undefinedOp0xC4DCFailed:
	mov si, testUndefined0xC4DCStr
	call handleUndefinedOpFailed

undefinedOp0xC4DD:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, 0x6666
	mov di, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov [es:inputVal1], di
	mov [es:inputVal2], bp
	push es
	db 0xC4, 0xDD				; les bx, [ds:di + bp]
	mov dx, es
	pop es
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4DDFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4DDFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4DE

undefinedOp0xC4DDFailed:
	mov si, testUndefined0xC4DDStr
	call handleUndefinedOpFailed

undefinedOp0xC4DE:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov [es:inputVal1], si
	mov [es:inputVal2], bp
	push es
	push ds
	mov di, ss
	mov ax, MYSEGMENT
	mov ss, ax
	mov ds, bx
	db 0xC4, 0xDE				; les bx, [ss:bp + si]
	mov dx, es
	mov ss, di
	pop ds
	pop es
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4DEFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4DEFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC4DF

undefinedOp0xC4DEFailed:
	mov si, testUndefined0xC4DEStr
	call handleUndefinedOpFailed

undefinedOp0xC4DF:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, 0x6666
	mov di, prepareData-0x4444	; dw 0xF0AB, 0x570D
	mov [es:inputVal1], di
	mov [es:inputVal2], bx
	push es
	db 0xC4, 0xDF				; les bx, [ds:bx + di]
	mov dx, es
	pop es
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC4DFFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC4DFFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5D8

undefinedOp0xC4DFFailed:
	mov si, testUndefined0xC4DFStr
	call handleUndefinedOpFailed


undefinedOp0xC5D8:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, prepareData-0x3333	; dw 0xF0AB, 0x570D
	mov cx, 0x1111
	mov dx, 0x2222
	mov bx, 0x3333
	mov bp, 0x4444
	mov si, 0x5555
	mov di, 0x6666
	mov [es:inputVal1], ax
	mov [es:inputVal2], bx
	push ds
	db 0xC5, 0xD8				; lds bx, [ds:bx + ax]
	mov dx, ds
	pop ds
	mov [es:testedResult1], bx
	mov [es:testedResult2], dx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5D8Failed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5D8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5D9

undefinedOp0xC5D8Failed:
	mov si, testUndefined0xC5D8Str
	call handleUndefinedOpFailed

undefinedOp0xC5D9:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, prepareData-0x3333	; dw 0xF0AB, 0x570D
	mov dx, 0x2222
	mov bx, 0x3333
	mov bp, 0x4444
	mov si, 0x5555
	mov di, 0x6666
	mov [es:inputVal1], cx
	mov [es:inputVal2], bx
	push ds
	db 0xC5, 0xD9				; lds bx, [ds:bx + cx]
	mov dx, ds
	pop ds
	mov [es:testedResult1], bx
	mov [es:testedResult2], dx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5D9Failed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5D9Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5DA

undefinedOp0xC5D9Failed:
	mov si, testUndefined0xC5D9Str
	call handleUndefinedOpFailed

undefinedOp0xC5DA:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, 0x6666
	mov [es:inputVal1], dx
	mov [es:inputVal2], bp
	push ds
	mov di, ss
	mov ax, MYSEGMENT
	mov ss, ax
	mov ds, bx
	db 0xC5, 0xDA				; lds bx, [ss:bp + dx]
	mov dx, ds
	mov ss, di
	pop ds
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5DAFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5DAFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5DB

undefinedOp0xC5DAFailed:
	mov si, testUndefined0xC5DAStr
	call handleUndefinedOpFailed

undefinedOp0xC5DB:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov bp, 0x5555
	mov si, 0x6666
	mov [es:inputVal1], bx
	mov [es:inputVal2], bp
	push ds
	mov di, ss
	mov ax, MYSEGMENT
	mov ss, ax
	mov ds, dx
	db 0xC5, 0xDB				; lds bx, [ss:bp + bx]
	mov dx, ds
	mov ss, di
	pop ds
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5DBFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5DBFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5DC

undefinedOp0xC5DBFailed:
	mov si, testUndefined0xC5DBStr
	call handleUndefinedOpFailed

undefinedOp0xC5DC:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, prepareData-0x7777	; dw 0xF0AB, 0x570D
	push ds
	mov di, sp
	mov sp, 0x7777
	mov [es:inputVal1], si
	mov [es:inputVal2], sp
	db 0xC5, 0xDC				; lds bx, [ds:si + sp]
	mov dx, ds
	mov sp, di
	pop ds
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5DCFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5DCFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5DD

undefinedOp0xC5DCFailed:
	mov si, testUndefined0xC5DCStr
	call handleUndefinedOpFailed

undefinedOp0xC5DD:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, 0x6666
	mov di, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov [es:inputVal1], di
	mov [es:inputVal2], bp
	push ds
	db 0xC5, 0xDD				; lds bx, [ds:di + bp]
	mov dx, ds
	pop ds
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5DDFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5DDFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5DE

undefinedOp0xC5DDFailed:
	mov si, testUndefined0xC5DDStr
	call handleUndefinedOpFailed

undefinedOp0xC5DE:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, prepareData-0x5555	; dw 0xF0AB, 0x570D
	mov [es:inputVal1], si
	mov [es:inputVal2], bp
	push ds
	mov di, ss
	mov ax, MYSEGMENT
	mov ss, ax
	mov ds, bx
	db 0xC5, 0xDE				; lds bx, [ss:bp + si]
	mov dx, ds
	mov ss, di
	pop ds
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5DEFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5DEFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xC5DF

undefinedOp0xC5DEFailed:
	mov si, testUndefined0xC5DEStr
	call handleUndefinedOpFailed

undefinedOp0xC5DF:
	mov byte [es:testedException], 0
	mov ax, 0xF0AB
	mov cx, 0x570D
	mov [es:expectedResult1], ax
	mov [es:expectedResult2], cx
	mov ax, 0x1111
	mov cx, 0x2222
	mov dx, 0x3333
	mov bx, 0x4444
	mov bp, 0x5555
	mov si, 0x6666
	mov di, prepareData-0x4444	; dw 0xF0AB, 0x570D
	mov [es:inputVal1], di
	mov [es:inputVal2], bx
	push ds
	db 0xC5, 0xDF				; lds bx, [ds:bx + di]
	mov dx, ds
	pop ds
	mov [es:testedResult1], dx
	mov [es:testedResult2], bx
	mov ax, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xC5DFFailed
	mov ax, [es:expectedResult2]
	xor ax, dx
	jnz undefinedOp0xC5DFFailed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xD6

undefinedOp0xC5DFFailed:
	mov si, testUndefined0xC5DFStr
	call handleUndefinedOpFailed


undefinedOp0xD6:
	mov byte [es:testedException], 0
	xor ax, ax
	mov [es:inputVal2], ax
	mov ax, 0x1001
	mov [es:inputVal1], ax
	mov bx, ax
	xor bl, bl
	mov [es:expectedResult1], bx
	add al, al				; Clear Carry
	pushf
	db 0xD6					; SALC Set AL on Carry
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	pop cx
	mov [es:expectedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD6Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xD6Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD6Failed

	mov ax, 0x2085
	mov [es:inputVal1], ax
	mov bx, ax
	mov bl, 0xFF
	mov [es:expectedResult1], bx
	add al, al				; Set Carry
	pushf
	db 0xD6					; SALC Set AL on Carry
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	pop cx
	mov [es:expectedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD6Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xD6Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xD8

undefinedOp0xD6Failed:
	mov si, testUndefined0xD6Str
	call handleUndefinedOpFailed


undefinedOp0xD8:
	xor ax, ax
	mov [es:testedException], al
	mov [es:testedFlags], ax
	mov [es:expectedFlags], ax
	mov ax, 0x78
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xD8, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x79
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xD9, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x7A
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xDA, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x7B
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xDB, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x7C
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xDC, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x7D
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xDD, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x7E
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xDE, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jnz undefinedOp0xD8Failed

	mov ax, 0x7F
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	db 0xDF, 0xC0					; FPO1
	add al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xD8Failed
	mov bl, [es:testedException]
	xor bl, 0
	jz undefinedOp0xF1

undefinedOp0xD8Failed:
	mov si, testUndefined0xD8Str
	call handleUndefinedOpFailed

undefinedOp0xF1:
	mov byte [es:expectedException], 0
	mov ax, 0x1C
	mov [es:inputVal1], ax
	mov bx, ax
	add bl, bl
	mov [es:expectedResult1], bx
	clc
;	db 0xF1, 0x01				; BRKS
	adc al, al
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xF1Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xF6C8

undefinedOp0xF1Failed:
	mov si, testUndefined0xF1Str
	call handleUndefinedOpFailed

undefinedOp0xF6C8:
	mov byte [es:testedException], 0
	mov byte [es:expectedException], 0
	mov ax, 0xD01A
	mov [es:inputVal1], ax
	mov bx, ax
	xor bx, bx						; Set Zero
	mov [es:expectedResult1], ax
	pushf
	db 0xF6, 0xC8, 0x90				; Test al, 0x90 ?
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	pop cx
	mov [es:expectedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xF6C8Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xF6C8Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xF7C8

undefinedOp0xF6C8Failed:
	mov si, testUndefined0xF6C8Str
	call handleUndefinedOpFailed

undefinedOp0xF7C8:
	mov byte [es:expectedException], 0
	mov ax, 0xD01A
	mov [es:inputVal1], ax
	mov bx, ax
	xor bx, bx							; Set Zero
	mov [es:expectedResult1], ax
	pushf
	db 0xF7, 0xC8, 0x90, 0x90			; Test ax, 0x9090 ?
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	pop cx
	mov [es:expectedFlags], cx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xF7C8Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xF7C8Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xFEF0

undefinedOp0xF7C8Failed:
	mov si, testUndefined0xF7C8Str
	call handleUndefinedOpFailed

undefinedOp0xFEF0:
	mov byte [es:expectedException], 0
	mov ax, 0xFE5A
	mov [es:inputVal1], ax
	mov [es:expectedResult1], ax
	mov dx, sp
	push dx						; Go down 1 step so we dont overwrite return value.
	pushf
	pop cx
	mov [es:expectedFlags], cx
	db 0xFE, 0xF0				; PUSH AX
	pop ax
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov sp, dx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xFEF0Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xFEF0Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xFFF8

undefinedOp0xFEF0Failed:
	mov si, testUndefined0xFEF0Str
	call handleUndefinedOpFailed

undefinedOp0xFFF8:
	mov byte [es:expectedException], 0
	mov ax, 0xFF37
	mov [es:inputVal1], ax
	mov [es:expectedResult1], ax
	mov dx, sp
	push ax
	mov ax, 0x55AA
	pushf
	pop cx
	mov [es:expectedFlags], cx
	db 0xFF, 0xF8				; undefined opcode, not PUSH AX
	pop ax
	pushf
	mov [es:testedResult1], ax
	pop cx
	mov [es:testedFlags], cx
	mov sp, dx
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xFFF8Failed
	mov bx, [es:testedFlags]
	xor cx, bx
	jnz undefinedOp0xFFF8Failed
	mov bl, [es:testedException]
	xor bl, [es:expectedException]
	jz undefinedOp0xFFD8

undefinedOp0xFFF8Failed:
	mov si, testUndefined0xFFF8Str
	call handleUndefinedOpFailed

undefinedOp0xFFD8:			; Call Far [ds:bx+ax], some emus use AX as both ofs & seg.
	mov ax, 0x1337
	mov [es:expectedResult1], ax
	mov ax, failOpFFD8
	mov [es:inputVal1], ax
	mov cx, 0x1111
	mov dx, 0x2222
	mov bx, opFFD8Data		; dw testOpFFD8, MYSEGMENT
	sub bx, ax
	mov bp, 0x4444
	mov si, 0x5555
	mov di, 0x6666
	db 0xFF, 0xD8			; Call Far [ds:bx+ax]
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xFFD8Failed
	jmp undefinedOp0xFF5E

testOpFFD8:
	mov ax, 0x1337
	retf

undefinedOp0xFFD8Failed:
	mov si, testUndefined0xFFD8Str
	call handleUndefinedOpFailed

undefinedOp0xFF5E:			; call far [bp], check if old value pushed before new value read.
	mov ax, testOpFF5E
	mov [es:expectedResult1], ax
	mov [es:inputVal1], ax
	mov cx, 0x7777
	mov dx, 0x5555
	mov bx, 0x6666
	mov si, 0x8888
	mov di, 0xBBBB
	push cs
	push failOpFF5E
	mov bp, sp
	pop ax
	pop ax
	call far [bp]			; Call Far [bp]
testOpFF5E:
	pop ax
	pop bx
testOpFF5ECont:
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xFF5EFailed
	jmp undefinedOp0xFFE8

failOpFF5E:
	pop ax
	pop ax
	mov ax, 0x1337
	jmp testOpFF5ECont

undefinedOp0xFF5EFailed:
	mov si, testUndefined0xFF5EStr
	call handleUndefinedOpFailed

undefinedOp0xFFE8:			; Bra Far [ds:bx+ax]
	mov ax, 0x2337
	mov [es:expectedResult1], ax
	mov ax, failOpFFE8
	and ax, 0xF00F
	mov [es:inputVal1], ax
	mov cx, 0x1111
	mov dx, 0x2222
	mov bx, opFFE8Data	; dw testOpFFE8, MYSEGMENT
	sub bx, ax
	mov bp, 0x4444
	mov si, 0x5555
	mov di, 0x6666
	db 0xFF, 0xE8			; Bra Far [ds:bx+ax]
testOpFFE8Cont:
	mov [es:testedResult1], ax
	mov bx, [es:expectedResult1]
	xor ax, bx
	jnz undefinedOp0xFFE8Failed
	jmp undefinedOpOk

testOpFFE8:
	mov ax, 0x2337
	jmp testOpFFE8Cont

undefinedOp0xFFE8Failed:
	mov si, testUndefined0xFFE8Str
	call handleUndefinedOpFailed

undefinedOpOk:
	jmp writeTestOk

handleUndefinedOpFailed:
	call writeString
	call printFailedResult
	call checkKeyInput
	xor al, 0
	jz undefinedOpFailedPop
	ret
undefinedOpFailedPop:
	pop ax
undefinedOpFailed:
	mov si, failedStr
	call writeString
	mov ax, 1
	ret

;-----------------------------------------------------------------------------
; Wait for input, A continue, B cancel.
;-----------------------------------------------------------------------------
checkKeyInput:
	hlt
	in al, IO_KEYPAD
	test al, PAD_A | PAD_B
	jnz checkKeyInput		; Make sure no input is held before.
keyLoop:
	hlt
	in al, IO_KEYPAD
	test al, PAD_A
	jnz keyContinue
	test al, PAD_B
	jnz keyCancel
	jmp keyLoop
keyContinue:
	mov al, 1
	ret
keyCancel:
	xor al, al
	ret
;-----------------------------------------------------------------------------
; Gets the next number from LFSR1 in AX
;-----------------------------------------------------------------------------
getLFSR1Value:
	mov ax, [es:lfsr1]
	shr ax, 1
	jnc noTaps1
	xor ax, 0x8016
noTaps1:
	mov [es:lfsr1], ax
	ret
;-----------------------------------------------------------------------------
; Gets the next number from LFSR2 in AX
;-----------------------------------------------------------------------------
getLFSR2Value:
	mov ax, [es:lfsr2]
	shr ax, 1
	jnc noTaps2
	xor ax, 0x8016
noTaps2:
	mov [es:lfsr2], ax
	ret
;-----------------------------------------------------------------------------
; Gets the next number from LFSR3 in AX & DX
;-----------------------------------------------------------------------------
getLFSR3Value:
	mov ax, [es:lfsr3]
	mov dx, [es:lfsr3+2]
	add ax, ax
	adc dx, dx
	jnc noTaps3
	xor ax, 0x0001
	xor dx, 0xEA00
noTaps3:
	mov [es:lfsr3], ax
	mov [es:lfsr3+2], dx
	ret
;-----------------------------------------------------------------------------
; Print expected result and flags plus tested result and flags.
;-----------------------------------------------------------------------------
printFailedResult8:
	hlt						; Wait for VBlank
	mov byte [es:isTesting], 0
	mov al, 10
	int 0x10
	mov si, inputStr
	call writeString

	mov ax, [es:inputVal2]
	call printHexB
	mov si, hexPrefixStr
	call writeString
	mov ax, [es:inputVal1]
	call printHexB
	mov si, fHexPrefixStr
	call writeString
	mov ax, [es:inputFlags]
	call printHexW
	mov al, 10
	int 0x10

	mov si, expectedStr
	call writeString
	mov si, valueStr
	call writeString
	mov ax, [es:expectedResult1]
	call printHexB
	mov si, flagsStr
	call writeString
	mov ax, [es:expectedFlags]
	call printHexW
	mov al, ' '
	int 0x10
	mov al, 'X'
	int 0x10
	mov al, [es:expectedException]
	add al, '0'
	int 0x10

	mov si, testedStr
	call writeString
	mov si, valueStr
	call writeString
	mov ax, [es:testedResult1]
	call printHexW
	mov si, flagsStr
	call writeString
	mov ax, [es:testedFlags]
	call printHexW
	mov al, ' '
	int 0x10
	mov al, 'X'
	int 0x10
	mov al, [es:testedException]
	add al, '0'
	int 0x10
	mov al, 10
	int 0x10

	ret
;-----------------------------------------------------------------------------
; Print expected result and flags plus tested result and flags.
;-----------------------------------------------------------------------------
printFailedResult:
	hlt						; Wait for VBlank
	mov byte [es:isTesting], 0
	mov al, 10
	int 0x10
	mov si, inputStr
	call writeString

	mov ax, [es:inputVal2]
	call printHexW
	mov si, hexPrefixStr
	call writeString
	mov ax, [es:inputVal1]
	call printHexW
	mov si, fHexPrefixStr
	call writeString
	mov ax, [es:inputFlags]
	call printHexW
	mov al, 10
	int 0x10

	mov si, expectedStr
	call writeString
	mov si, valueStr
	call writeString
	mov ax, [es:expectedResult1]
	call printHexW
	mov si, flagsStr
	call writeString
	mov ax, [es:expectedFlags]
	call printHexW
	mov al, ' '
	int 0x10
	mov al, 'X'
	int 0x10
	mov al, [es:expectedException]
	add al, '0'
	int 0x10

	mov si, testedStr
	call writeString
	mov si, valueStr
	call writeString
	mov ax, [es:testedResult1]
	call printHexW
	mov si, flagsStr
	call writeString
	mov ax, [es:testedFlags]
	call printHexW
	mov al, ' '
	int 0x10
	mov al, 'X'
	int 0x10
	mov al, [es:testedException]
	add al, '0'
	int 0x10
	mov al, 10
	int 0x10

	ret
;-----------------------------------------------------------------------------
; Print expected result and flags plus tested result and flags.
;-----------------------------------------------------------------------------
printFailedResult32:
	hlt						; Wait for VBlank
	mov byte [es:isTesting], 0
	mov al, 10
	int 0x10
	mov si, input32Str
	call writeString

	mov ax, [es:inputVal3]
	call printHexW
	mov ax, [es:inputVal2]
	call printHexW
	mov si, hexPrefixStr
	call writeString
	mov ax, [es:inputVal1]
	call printHexW
	mov si, fHexPrefixStr
	call writeString
	mov ax, [es:inputFlags]
	call printHexW
	mov al, 10
	int 0x10

	mov si, expectedStr
	call writeString
	mov si, valueStr
	call writeString
	mov ax, [es:expectedResult2]
	call printHexW
	mov ax, [es:expectedResult1]
	call printHexW
	mov si, fHexPrefixStr
	call writeString
	mov ax, [es:expectedFlags]
	call printHexW
	mov al, ' '
	int 0x10
	mov al, 'X'
	int 0x10
	mov al, [es:expectedException]
	add al, '0'
	int 0x10

	mov si, testedStr
	call writeString
	mov si, valueStr
	call writeString
	mov ax, [es:testedResult2]
	call printHexW
	mov ax, [es:testedResult1]
	call printHexW
	mov si, fHexPrefixStr
	call writeString
	mov ax, [es:testedFlags]
	call printHexW
	mov al, ' '
	int 0x10
	mov al, 'X'
	int 0x10
	mov al, [es:testedException]
	add al, '0'
	int 0x10
	mov al, 10
	int 0x10

	ret
;-----------------------------------------------------------------------------
; New Line, write OK, set result to OK.
;-----------------------------------------------------------------------------
endTestWriteOk:
	hlt						; Wait for VBlank
	mov byte [es:isTesting], 0
	mov al, 10
	int 0x10
writeTestOk:
	mov si, okStr
	call writeString
	xor ax, ax
	ret

;-----------------------------------------------------------------------------
; Clear tilemap line.
;-----------------------------------------------------------------------------
clearLine:
	mov bl, [es:cursorYPos]
	and bx, 0x1f
	shl bx, 6		; bx * MAP_TWIDTH
	mov di, backgroundMap
	add di, bx
	mov cx, MAP_TWIDTH
	mov ax, BG_CHR( ' ', 0, 0, 0, 0 ) ; BG_CHR(tile,pal,bank,hflip,vflip)
	rep stosw
	ret
;-----------------------------------------------------------------------------
; Clear foreground tilemap.
;-----------------------------------------------------------------------------
clearForegroundMap:
	mov di, foregroundMap
	jmp clearTileMap
;-----------------------------------------------------------------------------
; Clear background tilemap.
;-----------------------------------------------------------------------------
clearScreen:
	push cx
	mov di, backgroundMap
clearTileMap:
	; Clear a tilemap by writing space (0x20) to all locations.
	mov ax, BG_CHR( ' ', 0, 0, 0, 0 ) ; BG_CHR(tile,pal,bank,hflip,vflip)
	mov cx, MAP_TWIDTH * MAP_THEIGHT
	rep stosw
	xor ax, ax
	mov [es:cursorPos], ax
	mov [es:bgPos], ax
	pop cx
	ret
;-----------------------------------------------------------------------------
; Write text to background. si = source
;-----------------------------------------------------------------------------
writeString:
	mov cx, SCREEN_TWIDTH * SCREEN_THEIGHT
textLoop:
	lodsb
	int 0x10
	xor al, 0
	loopne textLoop
endString:
	ret

;-----------------------------------------------------------------------------
printHexW:
	push ax
	mov al, ah
	call printHexB
	pop ax
;-----------------------------------------------------------------------------
printHexB:
	push ax
	shr al, 0x04
	call printNibble
	pop ax
	and al, 0x0f
printNibble:
	cmp al, 0x09
	jg .letter
	add al, '0'
	int 0x10
	ret
.letter:
	add al, 'a' - 0xa
	int 0x10
	ret
;-----------------------------------------------------------------------------
; Our vblank interrupt handler
; It is called automatically whenever the vblank interrupt occurs, 
; that is, every time the screen is fully drawn.
;-----------------------------------------------------------------------------
vblankInterruptHandler:
	push ax
	push bx
	push di

	; globalFrameCounter++
	inc word [es:globalFrameCounter]

	mov ax, [es:bgPos]
	out IO_SCR1_SCRL_X, ax
	mov ax, [es:fgPos]
	out IO_SCR2_SCRL_X, ax

	mov al, [es:isTesting]
	xor al, 0
	jz skipValuePrint
	cmp al, 1
	jnz skipValue8x8Print
	mov byte [es:cursorXPos], 17
	mov al, [es:inputVal2]
	call printHexB
	mov byte [es:cursorXPos], 23
	mov al, [es:inputVal1]
	call printHexB
	cmp byte [es:inputCarry], 0
	jz skipValuePrint
	mov byte [es:cursorXPos], 26
	mov al, 'C'
	int 0x10
	jmp skipValuePrint
skipValue8x8Print:
	cmp al, 2
	jnz skipValue16x8Print
	mov byte [es:cursorXPos], 17
	mov ax, [es:inputVal2]
	call printHexW
	mov byte [es:cursorXPos], 25
	mov al, [es:inputVal1]
	call printHexB
	jmp skipValuePrint
skipValue16x8Print:
	cmp al, 3
	jnz skipValue16x16Print
	mov byte [es:cursorXPos], 15
	mov ax, [es:inputVal2]
	call printHexW
	mov byte [es:cursorXPos], 23
	mov ax, [es:inputVal1]
	call printHexW
	jmp skipValuePrint
skipValue16x16Print:
	cmp al, 4
	jnz skipValue8Print
	mov byte [es:cursorXPos], 17
	mov al, [es:inputVal1]
	call printHexB
	jmp skipValuePrint
skipValue8Print:
	cmp al, 5
	jnz skipValue16Print
	mov byte [es:cursorXPos], 17
	mov ax, [es:inputVal1]
	call printHexW
	jmp skipValuePrint
skipValue16Print:
	cmp al, 6
	jnz skipValue32x16Print
	mov byte [es:cursorXPos], 23
	mov ax, [es:inputVal1]
	call printHexW
	mov byte [es:cursorXPos], 15
	mov ax, [es:inputVal2]
	call printHexW
	mov byte [es:cursorXPos], 11
	mov ax, [es:inputVal3]
	call printHexW
	jmp skipValuePrint
skipValue32x16Print:
skipValuePrint:
acknowledgeVBlankInterrupt:
	mov al, INT_VBLANK_START
	out INT_CAUSE_CLEAR, al

	pop di
	pop bx
	pop ax
	iret

;-----------------------------------------------------------------------------
; The division error handler
; It is called if a division error occurs.
;-----------------------------------------------------------------------------
divisionErrorHandler:
	mov byte [es:testedException], 1
	iret
;-----------------------------------------------------------------------------
; The Trap/Brk handler
; It is called on Trap/Brk flag being set.
;-----------------------------------------------------------------------------
trapHandler:
	adc al, al
	push ax
	add sp, 6
	pop ax				; Get original flags
	and ah, 0xFE		; Clear Trap
	push ax				; Set back flags
	sub sp, 6
	mov byte [es:testedException], 1
	pop ax
	iret
;-----------------------------------------------------------------------------
; The NMI handler
;-----------------------------------------------------------------------------
nmiHandler:
	mov byte [es:testedException], 2
	iret
;-----------------------------------------------------------------------------
; The Int3 handler
; It is called on INT3 (0xCC).
;-----------------------------------------------------------------------------
int3InstructionHandler:
	mov byte [es:testedException], 3
	iret
;-----------------------------------------------------------------------------
; The BRKV handler
; It is called on BRKV (0xCE).
;-----------------------------------------------------------------------------
overflowExceptionHandler:
	mov byte [es:testedException], 4
	iret
;-----------------------------------------------------------------------------
; The BOUND/CHKIND handler
; It is called on bounds exception for CHKIND (0x62).
;-----------------------------------------------------------------------------
boundsExceptionHandler:
	mov byte [es:testedException], 5
	iret

;-----------------------------------------------------------------------------
; The undefined instruction handler
; It is called if trying to execute an undefined instruction (not on V30MZ).
;-----------------------------------------------------------------------------
undefinedInstructionHandler:
	mov byte [es:testedException], 6
	iret

;-----------------------------------------------------------------------------
; The POLL exception handler
; It is called if POLL instruction gives an exception (not on V30MZ).
;-----------------------------------------------------------------------------
pollExceptionHandler:
	mov byte [es:testedException], 7
	iret
;-----------------------------------------------------------------------------
; Write a char to background. al = char
;-----------------------------------------------------------------------------
outputCharHandler:
	push bx
	push cx
	push di

	cmp al, 10
	jz newLine
	mov cl, [es:cursorXPos]
	xor al, 0
	jz endOutput
	xor bh, bh
	mov bl, [es:cursorYPos]
	and bl, 0x1F
	shl bx, 5		; bx * MAP_TWIDTH
	add bl, cl
	shl bx, 1
	mov di, backgroundMap
	add di, bx
	stosb
	inc cl
	cmp cl, 28
	jnz endOutput
newLine:
	mov bl, [es:cursorYPos]
	inc bl
	mov al, bl
	sub al, SCREEN_THEIGHT-1
	jle notAtEnd
	and bl, 0x1F
	or bl, 0x40
	shl al, 3
	mov [es:bgYPos], al
notAtEnd:
	mov [es:cursorYPos], bl
	call clearLine
	xor cl, cl
endOutput:
	mov [es:cursorXPos], cl
	pop di
	pop cx
	pop bx
	iret

;-----------------------------------------------------------------------------
; Constants area
;-----------------------------------------------------------------------------

	align 2

PZSTable:
	db PSR_Z|PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0, 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P
	db 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P, PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0
	db 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P, PSR_P, 0, 0 ,PSR_P, 0, PSR_P, PSR_P, 0
	db PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0, 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P
	db 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P, PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0
	db PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0, 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P
	db PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0, 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P
	db 0, PSR_P, PSR_P, 0, PSR_P, 0, 0, PSR_P, PSR_P, 0, 0, PSR_P, 0, PSR_P, PSR_P, 0
	db PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S
	db PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S
	db PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S
	db PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S
	db PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S
	db PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S
	db PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S
	db PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S, PSR_S+PSR_P, PSR_S, PSR_S+PSR_P, PSR_S, PSR_S, PSR_P+PSR_S

DecTable:
	db 0xFF, 0x00
IncTable:
	db 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x0E, 0x0F, 0x10
	db 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18, 0x19, 0x1A, 0x1B, 0x1C, 0x1D, 0x1E, 0x1F, 0x20
	db 0x21, 0x22, 0x23, 0x24, 0x25, 0x26, 0x27, 0x28, 0x29, 0x2A, 0x2B, 0x2C, 0x2D, 0x2E, 0x2F, 0x30
	db 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x3A, 0x3B, 0x3C, 0x3D, 0x3E, 0x3F, 0x40
	db 0x41, 0x42, 0x43, 0x44, 0x45, 0x46, 0x47, 0x48, 0x49, 0x4A, 0x4B, 0x4C, 0x4D, 0x4E, 0x4F, 0x50
	db 0x51, 0x52, 0x53, 0x54, 0x55, 0x56, 0x57, 0x58, 0x59, 0x5A, 0x5B, 0x5C, 0x5D, 0x5E, 0x5F, 0x60
	db 0x61, 0x62, 0x63, 0x64, 0x65, 0x66, 0x67, 0x68, 0x69, 0x6A, 0x6B, 0x6C, 0x6D, 0x6E, 0x6F, 0x70
	db 0x71, 0x72, 0x73, 0x74, 0x75, 0x76, 0x77, 0x78, 0x79, 0x7A, 0x7B, 0x7C, 0x7D, 0x7E, 0x7F, 0x80
	db 0x81, 0x82, 0x83, 0x84, 0x85, 0x86, 0x87, 0x88, 0x89, 0x8A, 0x8B, 0x8C, 0x8D, 0x8E, 0x8F, 0x90
	db 0x91, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98, 0x99, 0x9A, 0x9B, 0x9C, 0x9D, 0x9E, 0x9F, 0xA0
	db 0xA1, 0xA2, 0xA3, 0xA4, 0xA5, 0xA6, 0xA7, 0xA8, 0xA9, 0xAA, 0xAB, 0xAC, 0xAD, 0xAE, 0xAF, 0xB0
	db 0xB1, 0xB2, 0xB3, 0xB4, 0xB5, 0xB6, 0xB7, 0xB8, 0xB9, 0xBA, 0xBB, 0xBC, 0xBD, 0xBE, 0xBF, 0xC0
	db 0xC1, 0xC2, 0xC3, 0xC4, 0xC5, 0xC6, 0xC7, 0xC8, 0xC9, 0xCA, 0xCB, 0xCC, 0xCD, 0xCE, 0xCF, 0xD0
	db 0xD1, 0xD2, 0xD3, 0xD4, 0xD5, 0xD6, 0xD7, 0xD8, 0xD9, 0xDA, 0xDB, 0xDC, 0xDD, 0xDE, 0xDF, 0xE0
	db 0xE1, 0xE2, 0xE3, 0xE4, 0xE5, 0xE6, 0xE7, 0xE8, 0xE9, 0xEA, 0xEB, 0xEC, 0xED, 0xEE, 0xEF, 0xF0
	db 0xF1, 0xF2, 0xF3, 0xF4, 0xF5, 0xF6, 0xF7, 0xF8, 0xF9, 0xFA, 0xFB, 0xFC, 0xFD, 0xFE, 0xFF, 0x00

div16Table0:
	dw 0x0000, 0x0000, 0x0001, 0x0001, 0x0004, 0xFFFC, 0x0006, 0x0071
	dw 0x0100, 0x0100, 0x1514, 0x2345, 0x7001, 0x874D, 0x9799, 0xFFFF
div16Table1:
	dw 0x0000, 0x0123, 0xD6A2, 0xB3F9, 0x2C47, 0xC4FB, 0x6D35, 0xD67A
	dw 0x308F, 0x09F3, 0x1D27, 0x7DEF, 0x9F2C, 0xCA49, 0x6E32, 0xEDCB
div16Table2:
	dw 0x8000, 0x8000, 0x4000, 0x5000, 0xC001, 0x1003, 0x7003, 0x305B
	dw 0x40C0, 0x7090, 0x4FCF, 0x683F, 0x7900, 0xA579, 0xE5E6, 0xFFFF

FontTilePalette:
	dw 0xFFF, 0x000

MonoFont:
	db 0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x18,0x18,0x18,0x08,0x10,0x00,0x18,0x00
	db 0x6C,0x6C,0x24,0x48,0x00,0x00,0x00,0x00,0x14,0x14,0xFE,0x28,0xFE,0x50,0x50,0x00
	db 0x10,0x7C,0x90,0x7C,0x12,0xFC,0x10,0x00,0x42,0xA4,0xA8,0x54,0x2A,0x4A,0x84,0x00
	db 0x30,0x48,0x38,0x62,0x94,0x88,0x76,0x00,0x18,0x18,0x08,0x10,0x00,0x00,0x00,0x00
	db 0x08,0x10,0x20,0x20,0x20,0x10,0x08,0x00,0x20,0x10,0x08,0x08,0x08,0x10,0x20,0x00
	db 0x10,0x92,0x54,0x38,0x38,0x54,0x92,0x00,0x10,0x10,0x10,0xFE,0x10,0x10,0x10,0x00
	db 0x00,0x00,0x00,0x30,0x30,0x10,0x20,0x00,0x00,0x00,0x00,0xFE,0x00,0x00,0x00,0x00
	db 0x00,0x00,0x00,0x00,0x00,0x60,0x60,0x00,0x02,0x04,0x08,0x10,0x20,0x40,0x80,0x00

	db 0x3C,0x42,0x46,0x5A,0x62,0x42,0x3C,0x00,0x08,0x38,0x08,0x08,0x08,0x08,0x08,0x00
	db 0x3C,0x42,0x42,0x0C,0x30,0x40,0x7E,0x00,0x3C,0x42,0x02,0x1C,0x02,0x42,0x3C,0x00
	db 0x0C,0x14,0x24,0x44,0x7E,0x04,0x04,0x00,0x7E,0x40,0x7C,0x02,0x02,0x42,0x3C,0x00
	db 0x3C,0x40,0x7C,0x42,0x42,0x42,0x3C,0x00,0x7E,0x02,0x04,0x08,0x08,0x10,0x10,0x00
	db 0x3C,0x42,0x42,0x3C,0x42,0x42,0x3C,0x00,0x3C,0x42,0x42,0x42,0x3E,0x02,0x3C,0x00
	db 0x00,0x18,0x18,0x00,0x18,0x18,0x00,0x00,0x00,0x18,0x18,0x00,0x18,0x08,0x10,0x00
	db 0x00,0x08,0x10,0x20,0x10,0x08,0x00,0x00,0x00,0x00,0x3C,0x00,0x3C,0x00,0x00,0x00
	db 0x00,0x10,0x08,0x04,0x08,0x10,0x00,0x00,0x3C,0x62,0x62,0x0C,0x18,0x00,0x18,0x00

	db 0x7C,0x82,0xBA,0xA2,0xBA,0x82,0x7C,0x00,0x10,0x28,0x28,0x44,0x7C,0x82,0x82,0x00
	db 0x7C,0x42,0x42,0x7C,0x42,0x42,0x7C,0x00,0x1C,0x22,0x40,0x40,0x40,0x22,0x1C,0x00
	db 0x78,0x44,0x42,0x42,0x42,0x44,0x78,0x00,0x7E,0x40,0x40,0x7E,0x40,0x40,0x7E,0x00
	db 0x7E,0x40,0x40,0x7C,0x40,0x40,0x40,0x00,0x3C,0x42,0x80,0x9E,0x82,0x46,0x3A,0x00
	db 0x42,0x42,0x42,0x7E,0x42,0x42,0x42,0x00,0x10,0x10,0x10,0x10,0x10,0x10,0x10,0x00
	db 0x02,0x02,0x02,0x02,0x42,0x42,0x3C,0x00,0x42,0x44,0x48,0x50,0x68,0x44,0x42,0x00
	db 0x40,0x40,0x40,0x40,0x40,0x40,0x7E,0x00,0x82,0xC6,0xAA,0x92,0x82,0x82,0x82,0x00
	db 0x42,0x62,0x52,0x4A,0x46,0x42,0x42,0x00,0x38,0x44,0x82,0x82,0x82,0x44,0x38,0x00

	db 0x7C,0x42,0x42,0x7C,0x40,0x40,0x40,0x00,0x38,0x44,0x82,0x82,0x8A,0x44,0x3A,0x00
	db 0x7C,0x42,0x42,0x7C,0x48,0x44,0x42,0x00,0x3C,0x42,0x40,0x3C,0x02,0x42,0x3C,0x00
	db 0xFE,0x10,0x10,0x10,0x10,0x10,0x10,0x00,0x42,0x42,0x42,0x42,0x42,0x42,0x3C,0x00
	db 0x82,0x82,0x44,0x44,0x28,0x28,0x10,0x00,0x82,0x92,0x92,0xAA,0xAA,0x44,0x44,0x00
	db 0x82,0x44,0x28,0x10,0x28,0x44,0x82,0x00,0x82,0x44,0x28,0x10,0x10,0x10,0x10,0x00
	db 0x7E,0x04,0x08,0x10,0x20,0x40,0x7E,0x00,0x18,0x10,0x10,0x10,0x10,0x10,0x18,0x00
	db 0x80,0x40,0x20,0x10,0x08,0x04,0x02,0x00,0x18,0x08,0x08,0x08,0x08,0x08,0x18,0x00
	db 0x10,0x28,0x44,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0xFE,0x00

	db 0x08,0x10,0x18,0x18,0x00,0x00,0x00,0x00,0x00,0x78,0x04,0x7C,0x84,0x84,0x7E,0x00
	db 0x40,0x40,0x7C,0x42,0x42,0x42,0x3C,0x00,0x00,0x00,0x3C,0x42,0x40,0x42,0x3C,0x00
	db 0x02,0x02,0x3E,0x42,0x42,0x42,0x3C,0x00,0x00,0x00,0x3C,0x42,0x7E,0x40,0x3E,0x00
	db 0x0C,0x10,0x3E,0x10,0x10,0x10,0x10,0x00,0x00,0x3C,0x42,0x42,0x3E,0x02,0x7C,0x00
	db 0x40,0x40,0x7C,0x42,0x42,0x42,0x42,0x00,0x18,0x18,0x00,0x08,0x08,0x08,0x08,0x00
	db 0x06,0x06,0x00,0x02,0x42,0x42,0x3C,0x00,0x20,0x20,0x26,0x28,0x30,0x28,0x26,0x00
	db 0x30,0x10,0x10,0x10,0x10,0x10,0x10,0x00,0x00,0x80,0xEC,0x92,0x92,0x92,0x92,0x00
	db 0x00,0x40,0x78,0x44,0x44,0x44,0x44,0x00,0x00,0x00,0x3C,0x42,0x42,0x42,0x3C,0x00

	db 0x00,0x3C,0x42,0x42,0x7C,0x40,0x40,0x00,0x00,0x78,0x84,0x84,0x7C,0x04,0x06,0x00
	db 0x00,0x00,0x5C,0x62,0x40,0x40,0x40,0x00,0x00,0x00,0x3E,0x40,0x3C,0x02,0x7C,0x00
	db 0x00,0x10,0x7C,0x10,0x10,0x10,0x0E,0x00,0x00,0x00,0x42,0x42,0x42,0x42,0x3F,0x00
	db 0x00,0x00,0x42,0x42,0x24,0x24,0x18,0x00,0x00,0x00,0x92,0x92,0x92,0x92,0x6C,0x00
	db 0x00,0x00,0x42,0x24,0x18,0x24,0x42,0x00,0x00,0x00,0x42,0x42,0x3E,0x02,0x7C,0x00
	db 0x00,0x00,0x7E,0x02,0x3C,0x40,0x7E,0x00,0x08,0x10,0x10,0x20,0x10,0x10,0x08,0x00
	db 0x10,0x10,0x10,0x00,0x10,0x10,0x10,0x00,0x20,0x10,0x10,0x08,0x10,0x10,0x20,0x00
	db 0x00,0x00,0x60,0x92,0x0C,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00

pcv2udl:
	db 0x0, 0x8, 0x0, 0x8, 0x4, 0xC, 0x4, 0xC, 0x1, 0x9, 0x1, 0x9, 0x5, 0xD, 0x5, 0xD
pcv2rev:
	db 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x1
pcv2pcc:
	db 0x0, 0x8, 0x0, 0x4, 0x8, 0xC, 0x8, 0xC, 0x0, 0x4, 0x0, 0x4, 0x8, 0xC, 0x8, 0xC

prepareData:
	dw 0xF0AB, 0x570D
opFFD8Data:
	dw testOpFFD8, MYSEGMENT
opFFE8Data:
	dw testOpFFE8, MYSEGMENT

alphabet: db "ABCDEFGHIJKLMNOPQRSTUVWXYZ!", 10, 0
alphabet2: db "abcdefghijklmnopqrstuvwxyz.,", 10, 0

headLineStr: db "WonderSwan CPU Test 20261206",10 , 0

menuTestAllStr: db "  Test All.",10 , 0
menuTestLogicStr: db "  Test Logic.",10 , 0
menuTestArithmeticStr: db "  Test Arithmetic.",10 , 0
menuTestRotShiftStr: db "  Test Rotate & Shift.",10 , 0
menuTestMiscStr: db "  Test Misc.",10 , 0
menuTestMultiplicationStr: db "  Test Multiplication.",10 , 0
menuTestDivisionStr: db "  Test Division.",10 , 0
menuTestSDivisionStr: db "  Test Signed Division.",10 , 0

testingEquStr: db "Equal by CMP, SUB & XOR", 10, 0
testingAnd8Str: db "Logical AND bytes", 10, 0
testingAnd16Str: db "Logical AND words", 10, 0
testingOr8Str: db "Logical OR bytes", 10, 0
testingOr16Str: db "Logical OR words", 10, 0
testingTest8Str: db "Logical TEST bytes", 10, 0
testingTest16Str: db "Logical TEST words", 10, 0
testingXor8Str: db "Logical XOR bytes", 10, 0
testingXor16Str: db "Logical XOR words", 10, 0
testingNot8Str: db "Logical NOT bytes", 10, 0
testingNot16Str: db "Logical NOT words", 10, 0
testingInc8Str: db "INC bytes", 10, 0
testingInc16Str: db "INC words", 10, 0
testingDec8Str: db "DEC bytes", 10, 0
testingDec16Str: db "DEC words", 10, 0

testingAdd8Str: db "ADD bytes", 10, 0
testingAdd16Str: db "ADD words", 10, 0
testingSub8Str: db "SUB bytes", 10, 0
testingSub16Str: db "SUB words", 10, 0
testingCmp8Str: db "CMP bytes", 10, 0
testingNeg8Str: db "NEG bytes", 10, 0
testingAdc8Str: db "ADC/ADDC bytes", 10, 0
testingAdc16Str: db "ADC/ADDC words", 10, 0
testingSbb8Str: db "SBB/SUBC bytes", 10, 0
testingSbb16Str: db "SBB/SUBC words", 10, 0

testingRol8Str:  db "ROL bytes by CL", 10, 0
testingRol16Str: db "ROL words by CL", 10, 0
testingRor8Str:  db "ROR bytes by CL", 10, 0
testingRor16Str: db "ROR words by CL", 10, 0
testingRcl8Str:  db "RCL/ROLC bytes by CL", 10, 0
testingRcl16Str: db "RCL/ROLC words by CL", 10, 0
testingRcr8Str:  db "RCR/RORC bytes by CL", 10, 0
testingRcr16Str: db "RCR/RORC words by CL", 10, 0
testingShl8Str:  db "SHL bytes by CL", 10, 0
testingShl16Str: db "SHL words by CL", 10, 0
testingShr8Str:  db "SHR bytes by CL", 10, 0
testingShr16Str: db "SHR words by CL", 10, 0
testingSar8Str:  db "SAR/SHRA bytes by CL", 10, 0
testingSar16Str: db "SAR/SHRA words by CL", 10, 0

testingAaaStr: db "AAA/ADJBA", 10, 0
testingAasStr: db "AAS/ADJBS", 10, 0
testingDaaStr: db "DAA/ADJ4A", 10, 0
testingDasStr: db "DAS/ADJ4S", 10, 0

testingBoundStr: db "BOUND/CHKIND", 10, 0

testingMulu8Str: db "Unsigned Multiplication 8*8", 10, 0
testingMuls8Str: db "Signed Multiplication 8*8", 10, 0
testingMulu16Str: db "Unsigned Multiplicatio 16*16", 0
testingMuls16Str: db "Signed Multiplication 16*16", 10, 0
testingMulsIm16Str: db "Signed Immediate Mul 16*16", 10, 0
testingMuls168Str: db "Signed Immediate Mul 16*8", 10, 0

testingDivuStr: db "Unsigned Division 16/8", 10, 0
testingDivsStr: db "Signed Division 16/8", 10, 0
testingDivu16Str: db "Unsigned Division 32/16", 10, 0
testingDivs16Str: db "Signed Division 32/16", 10, 0
testingAamStr: db "AAM/CVTBD (division 8/8)", 10, 0
testingAadStr: db "AAD/CVTDB (mulu 8*8, add 8)", 10, 0

testingTrapStr: db "BREAK/TRAP", 10, 0

testingJmpStr: db "Conditional JMP/BRA", 10, 0

testingStackStr: db "Stack Manipulation", 10, 0
testPushSPStr: db "PUSH SP", 10, 0
testPopSPStr: db "POP SP", 10, 0
testPushaStr: db "PUSHA", 10, 0
testPopaStr: db "POPA", 10, 0
testEnterStr: db "ENTER/PREPARE", 10, 0
testLeaveStr: db "LEAVE/DISPOSE", 10, 0

testingUndefinedStr: db "Undefined instructions", 10, 0
testUndefined0x0FStr: db "Undefined opcode 0x0F", 10, 0
testUndefined0x63Str: db "ARPL opcode 0x63", 10, 0
testUndefined0x64Str: db "REPNC opcode 0x64", 10, 0
testUndefined0x65Str: db "REPC opcode 0x65", 10, 0
testUndefined0x66Str: db "FPO2 opcode 0x66", 10, 0
testUndefined0x67Str: db "FPO2 opcode 0x67", 10, 0
testUndefined0x8CF8Str: db "MOV WSREG opcode 0x8CF8", 10, 0
testUndefined0x8DC8Str: db "LEA dx,[bx+ax] op 0x8DC8", 10, 0
testUndefined0x8DC9Str: db "LEA dx,[bx+cx] op 0x8DC9", 10, 0
testUndefined0x8DCAStr: db "LEA dx,[bp+dx] op 0x8DCA", 10, 0
testUndefined0x8DCBStr: db "LEA dx,[bp+bx] op 0x8DCB", 10, 0
testUndefined0x8DCCStr: db "LEA dx,[si+sp] op 0x8DCC", 10, 0
testUndefined0x8DCDStr: db "LEA dx,[di+bp] op 0x8DCD", 10, 0
testUndefined0x8DCEStr: db "LEA dx,[bp+si] op 0x8DCE", 10, 0
testUndefined0x8DCFStr: db "LEA dx,[bx+di] op 0x8DCF", 10, 0
testUndefined0x8EF8Str: db "MOV SREGW opcode 0x8EF8", 10, 0
testUndefined0x8FC0Str: db "POP WORD ax opcode 0x8FC0", 10, 0
testUndefined0x9BStr: db "WAIT/POLL opcode 0x9B", 10, 0
testUndefined0xC0F0Str: db "Undefined opcode 0xC0F0", 10, 0
testUndefined0xC1F0Str: db "Undefined opcode 0xC1F0", 10, 0
testUndefined0xC4D8Str: db "LES bx,[ds:bx+ax] op 0xC4D8", 10, 0
testUndefined0xC4D9Str: db "LES bx,[ds:bx+cx] op 0xC4D9", 10, 0
testUndefined0xC4DAStr: db "LES bx,[ss:bp+dx] op 0xC4DA", 10, 0
testUndefined0xC4DBStr: db "LES bx,[ss:bp+bx] op 0xC4DB", 10, 0
testUndefined0xC4DCStr: db "LES bx,[ds:si+sp] op 0xC4DC", 10, 0
testUndefined0xC4DDStr: db "LES bx,[ds:di+bp] op 0xC4DD", 10, 0
testUndefined0xC4DEStr: db "LES bx,[ss:bp+si] op 0xC4DE", 10, 0
testUndefined0xC4DFStr: db "LES bx,[ds:bx+di] op 0xC4DF", 10, 0
testUndefined0xC5D8Str: db "LDS bx,[ds:bx+ax] op 0xC5D8", 10, 0
testUndefined0xC5D9Str: db "LDS bx,[ds:bx+cx] op 0xC5D9", 10, 0
testUndefined0xC5DAStr: db "LDS bx,[ss:bp+dx] op 0xC5DA", 10, 0
testUndefined0xC5DBStr: db "LDS bx,[ss:bp+bx] op 0xC5DB", 10, 0
testUndefined0xC5DCStr: db "LDS bx,[ds:si+sp] op 0xC5DC", 10, 0
testUndefined0xC5DDStr: db "LDS bx,[ds:di+bp] op 0xC5DD", 10, 0
testUndefined0xC5DEStr: db "LDS bx,[ss:bp+si] op 0xC5DE", 10, 0
testUndefined0xC5DFStr: db "LDS bx,[ds:bx+di] op 0xC5DF", 10, 0
testUndefined0xD6Str: db "SALC opcode 0xD6", 10, 0
testUndefined0xD8Str: db "ESC/FPO1 opcode 0xD8-0xDF", 10, 0
testUndefined0xF1Str: db "INT1/BRKS opcode 0xF1", 10, 0
testUndefined0xF6C8Str: db "Undefined opcode 0xF6C8", 10, 0
testUndefined0xF7C8Str: db "Undefined opcode 0xF7C8", 10, 0
testUndefined0xFEF0Str: db "Undefined opcode 0xFEF0", 10, 0
testUndefined0xFFF8Str: db "Undefined opcode 0xFFF8", 10, 0
testUndefined0xFFD8Str: db "Call Far [ds:bx+ax] 0xFFD8", 10, 0
testUndefined0xFF5EStr: db "Call Far [bp]", 10, 0
testUndefined0xFFE8Str: db "Jmp Far [ds:bx+ax] op 0xFFE8", 10, 0

test8InputStr: db "Testing Input: 0x00", 0
test16InputStr: db "Testing Input: 0x0000", 0
test8x8InputStr: db "Testing Input: 0x00, 0x00", 0
test16x8InputStr: db "Testing Input: 0x0000, 0x00", 0
test16x16InputStr: db "Testing Inp: 0x0000, 0x0000", 0
test32x16InputStr: db "Testing: 0x00000000, 0x0000", 0
inputStr: db "Input:0x", 0
input32Str: db "I:0x", 0
expectedStr: db "Expected Result:", 10, 0
testedStr: db "Tested Result:", 10, 0
valueStr: db "Value:0x",0
flagsStr: db " Flags:0x",0
okStr: db "Ok!", 10, 0
failedStr: db "Failed!", 10, 0
preFlagStr: db "PreF: ", 0
postFlagStr: db "PostF: ", 0
hexPrefixStr: db " 0x",0
fHexPrefixStr: db " F:0x",0

joFailedStr: db "JO/BV Failed", 10, 0
jnoFailedStr: db "JNO/BNV Failed", 10, 0
jbFailedStr: db "JB/JNAE/JC/BC/BL Failed", 10, 0
jnbFailedStr: db "JNB/JAE/JNC/BNC/BNL Failed", 10, 0
jzFailedStr: db "JZ/JE/BE/BZ Failed", 10, 0
jnzFailedStr: db "JNZ/JNE/BNE/BNZ Failed", 10, 0
jbeFailedStr: db "JBE/JNA/BNH Failed", 10, 0
jnbeFailedStr: db "JNBE/JA/BH Failed", 10, 0
jsFailedStr: db "JS/BN Failed", 10, 0
jnsFailedStr: db "JNS/BP Failed", 10, 0
jpFailedStr: db "JP/JPE/BPE Failed", 10, 0
jnpFailedStr: db "JNP/JPO/BPO Failed", 10, 0
jlFailedStr: db "JL/JNGE/BLT Failed", 10, 0
jnlFailedStr: db "JNL/JGE/BGE Failed", 10, 0
jleFailedStr: db "JLE/JNG/BLE Failed", 10, 0
jnleFailedStr: db "JNLE/JG/BGT Failed", 10, 0

author: db "Written by Fredrik Ahlström, 2023"

SECTION code2 start=0xFF000

failOpFFD8:
	mov ax, 0x57A9
	retf

SECTION code3 start=0xFF011

failOpFFE8:
	mov ax, 0xA351
	jmp testOpFFE8Cont

	ROM_HEADER initialize, MYSEGMENT, RH_WS_COLOR, RH_ROM_4MBITS, RH_NO_SRAM, RH_HORIZONTAL

SECTION .bss start=0x0100 ; Keep space for Int Vectors

globalFrameCounter: resw 1
bgPos:
bgXPos: resb 1
bgYPos: resb 1
fgPos:
fgXPos: resb 1
fgYPos: resb 1
cursorPos:
cursorXPos: resb 1
cursorYPos: resb 1
menuXPos: resb 1
menuYPos: resb 1
keysHeld: resb 1
keysDown: resb 1

lfsr1: resw 1
lfsr2: resw 1
lfsr3: resw 2

inputVal1: resw 1
inputVal2: resw 1
inputVal3: resw 1
inputFlags: resw 1
inputCarry: resw 1

testedResult1: resw 1
testedResult2: resw 1
testedFlags: resw 1
testedException: resw 1		; If a (division) exception occurred.

expectedResult1: resw 1
expectedResult2: resw 1
expectedFlags: resw 1
expectedException: resw 1

boundLow: resw 1
boundHigh: resw 1

muluFlags: resw 1

isTesting: resb 1			; If currently running test.
dummy: resb 1

selfModifyingCode: resb 8
