# extra args go to nasm, e.g. sh build.sh -DWITH_GAMEOVER
NASM="${NASM:-nasm}"
command -v "$NASM" >/dev/null 2>&1 || NASM=../nasm-3.02/nasm.exe
"$NASM" -f bin -o tinytris.com "$@" tinytris.asm && \
(hexdump -C tinytris.com 2>/dev/null || xxd tinytris.com) && \
stat -c '%n: %s bytes' tinytris.com
