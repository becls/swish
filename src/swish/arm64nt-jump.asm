; Copyright 2026 Indigo BioAutomation, Inc.
;
; Permission is hereby granted, free of charge, to any person
; obtaining a copy of this software and associated documentation
; files (the "Software"), to deal in the Software without
; restriction, including without limitation the rights to use, copy,
; modify, merge, publish, distribute, sublicense, and/or sell copies
; of the Software, and to permit persons to whom the Software is
; furnished to do so, subject to the following conditions:
;
; The above copyright notice and this permission notice shall be
; included in all copies or substantial portions of the Software.
;
; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
; SOFTWARE.

; Swish's setjmp/longjmp for Windows on Arm64.
; MSVC's longjmp unwinds the stack using each function's unwind info.
; osi_exit jumps back past Chez Scheme frames, which have no unwind info,
; so MSVC's longjmp fails with STATUS_BAD_FUNCTION_TABLE (0xC00000FF).
; These versions only save and restore the callee-saved registers.

        AREA .text, CODE, READONLY
        EXPORT swish_setjmp
        EXPORT swish_longjmp

swish_setjmp                    ; int swish_setjmp(void* buf)
        stp  x18, x19, [x0, #0]
        stp  x20, x21, [x0, #16]
        stp  x22, x23, [x0, #32]
        stp  x24, x25, [x0, #48]
        stp  x26, x27, [x0, #64]
        stp  x28, x29, [x0, #80]
        mov  x2, sp
        stp  x30, x2,  [x0, #96]
        stp  d8,  d9,  [x0, #112]
        stp  d10, d11, [x0, #128]
        stp  d12, d13, [x0, #144]
        stp  d14, d15, [x0, #160]
        mov  x0, #0
        ret

swish_longjmp                   ; void swish_longjmp(void* buf, int v)
        ldp  x18, x19, [x0, #0]
        ldp  x20, x21, [x0, #16]
        ldp  x22, x23, [x0, #32]
        ldp  x24, x25, [x0, #48]
        ldp  x26, x27, [x0, #64]
        ldp  x28, x29, [x0, #80]
        ldp  x30, x2,  [x0, #96]
        mov  sp, x2
        ldp  d8,  d9,  [x0, #112]
        ldp  d10, d11, [x0, #128]
        ldp  d12, d13, [x0, #144]
        ldp  d14, d15, [x0, #160]
        mov  x0, x1             ; setjmp "returns" v
        ret

        END
