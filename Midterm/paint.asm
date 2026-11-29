// paint.asm - 16x16 block moved with arrow keys, leaves a black trail
// Variables: col=16, row=17, ret=18, key=19, addr=20, i=21 (assigned automatically)
// col = 0..31 (screen word), row = 0..240 (pixel row, step 16)

// The screen is 512×256 pixels
// 32 words per row (each word = 16 pixels)

// ---------- INIT: start at center, draw first block ----------
    @15
    D=A
    @col
    M=D    // col = 15  (center-ish horizontally)
    @128
    D=A
    @row
    M=D   // row = 128 (middle of screen vertically)
    @RET_START
    D=A
    @ret
    M=D   // set return address
    @PAINT
    0;JMP   // call PAINT
(RET_START)

// ---------- MAIN LOOP: wait for a key ----------
(MAIN)
    @KBD
    D=M
    @key
    M=D
    @MAIN
    D;JEQ           // no key -> keep waiting

    @key
    D=M
    @130  // Left arrow
    D=D-A
    @LEFT
    D;JEQ
    @key
    D=M
    @131  // Up arrow
    D=D-A
    @UP
    D;JEQ
    @key
    D=M
    @132  // Right arrow
    D=D-A
    @RIGHT
    D;JEQ
    @key
    D=M
    @133  // Down arrow
    D=D-A
    @DOWN
    D;JEQ
    @RELEASE
    0;JMP           // any other key: ignore

// ---------- MOVEMENT with border checks ----------
(LEFT)
    @col
    D=M
    @RELEASE
    D;JEQ           // col == 0 -> left edge, no move
    @col
    M=M-1
    @REDRAW
    0;JMP

(RIGHT)
    @col
    D=M
    @31
    D=D-A
    @RELEASE
    D;JEQ           // col == 31 -> right edge, no move
    @col
    M=M+1
    @REDRAW
    0;JMP

(UP)
    @row
    D=M
    @RELEASE
    D;JEQ           // row == 0 -> top edge, no move
    @16
    D=A
    @row
    M=M-D
    @REDRAW
    0;JMP

(DOWN)
    @row
    D=M
    @240
    D=D-A
    @RELEASE
    D;JEQ           // row == 240 -> bottom edge, no move
    @16
    D=A
    @row
    M=D+M
    @REDRAW
    0;JMP

// ---------- DRAW at new position, then wait for key release ----------
(REDRAW)
    @RET_REDRAW
    D=A
    @ret
    M=D
    @PAINT
    0;JMP
(RET_REDRAW)

(RELEASE)
    @KBD
    D=M
    @RELEASE
    D;JNE           // key still pressed -> wait
    @MAIN
    0;JMP

// ---------- PAINT: fill 16 rows of one word at (row, col) ----------
// addr = SCREEN + row*32 + col
(PAINT)
    @row
    D=M
    @addr
    M=D             // addr = row
    D=D+M           // row*2
    M=D
    D=D+M           // row*4
    M=D
    D=D+M           // row*8
    M=D
    D=D+M           // row*16
    M=D
    D=D+M           // row*32
    @SCREEN
    D=D+A           // D = SCREEN + row*32
    @col
    D=D+M           // D = SCREEN + row*32 + col
    @addr
    M=D             // addr = SCREEN + row*32 + col

    @16
    D=A
    @i
    M=D             // 16 rows to paint
(PAINT_LOOP)
    @addr
    A=M
    M=-1            // *addr = -1 (black word = 16 black pixels)
    @32
    D=A
    @addr
    M=D+M           // addr += 32 (next screen row)
    @i
    MD=M-1
    @PAINT_LOOP
    D;JGT

    @ret
    A=M
    0;JMP           // return to caller