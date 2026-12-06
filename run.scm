;; srfi-4 must be imported before loading src/*.scm: it enables the
;; #u8(...) read syntax they use (csi -s does not load ~/.csirc).
(import scheme
        (chicken load)
        test
        bitstring
        srfi-4)

(load-relative "./src/common.scm")
(import (chip8 common))

(load-relative "./src/cpu.scm")
(import (chip8 cpu))

(load-relative "./src/disassembler.scm")
(import (chip8 disassembler))

(load-relative "./src/emulator.scm")

(import (chip8 emulator))
