# About

Tetris in 256 bytes or less. Currently at 168 bytes (171 with game over) as a DOS .COM; complete with rotation, collision, all seven tetraminos, lines being removed and dropping pieces.

As far as I know this was the first complete Tetris in 256 bytes or less. There are other tiny implementations out there, all seriously impressive, but the ones I've found alter the original concept in some way (usually by dropping or changing tetraminos). This one does not.

Keys: `j` rotate, `k` left, `l` right. Anything else is ignored.

# Building

Needs nasm.

```
nasm -f bin -o tinytris.com tinytris.asm
```

Defines (`-D...`):

- `WITH_GAMEOVER` - freeze when a piece lands on the top row. +3 bytes (171). Without it the pieces just keep coming when the board is full.
- `WITH_STRICT` - don't trust DI from the .COM loader, set it from SP. +2 bytes (170). Every DOS I know of leaves DI=0xFFFE at entry, so the default build relies on it.
- `WITH_BOOT_SECTOR` - 512 byte boot sector instead of a .COM. Sets up segments, SP and CH itself since the BIOS guarantees none of it. Runs at 0400:3C00 so the board (seg:FFFE wrapping to seg:0000) lands at linear 0x4000 instead of on the IVT. Implies `WITH_STRICT`.

# Code walk-through

- **One self-modifying routine does test and draw.** `piece_op` walks the piece a nibble per row, shifts it to the x position and applies it to the board word with an opcode that is patched at runtime: `and` for collision test, `xor` to toggle the piece on or off. The result is or'ed into DI, so ZF on return says collision or not. `piece_test` sets AL and falls into `piece_toggle` through a `db 0x3D` that eats the toggle's `mov al`.
- **The board is the stack.** 24 rows of one word each at SP, 0xFFFE wrapping to 0x0000. Walls at bits 15, 4 and 3, the ten cells at 14..5, so the draw loop just `shl`s the row out and `salc; cbw` is the colour. A full row is 0xFFF8, the floor is BX (0xFFFE) and sorts above it. Only the top row has a negative address, so the row shift ends on SF.
- **Rotation is a 17-bit rotate.** 90 degrees on a 4x4 mask maps bit p to (13(p+1)-1) mod 17. `shr dx,1 / rcr ax,13` sixteen times.
- **The piece table is code.** Seven bytes, one per piece. They are the ModRM of `add cx,ax`, a 3-byte `adc` filler and the `call piece_test` opcode and displacement, stored minus 0x4E and fixed at spawn with `add dl,0x4E`. `WITH_GAMEOVER` moves the displacement, so that build gets a plain table.
- **Undo is pusha/popa, no balancing.** SP is reset to BX every frame, so a move is tried live after `pusha` and only `popa`'d back on collision. Keys decode with `aam 3; cbw; dec ax` straight into `add cx,ax`. Gravity counts in bits 5-7 of CL above the shift count.

# Assumptions

Standard DOS .COM entry state and nothing else:

- CS=DS=ES=SS, SP=DI=0xFFFE, CH=0
- 80x25 colour text mode
- BIOS INT 16h, PIT readable at port 0x40
- 80186 instructions plus `salc`
