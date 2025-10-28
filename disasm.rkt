#lang racket

(require "library.rkt")

(define args (current-command-line-arguments))

(unless (= (vector-length args) 1)
  (displayln "Usage: racket ./disasm.rkt test.rom")
  (exit 1))

(define rom-filename (vector-ref args 0))
(define rom-contents #"")
(call-with-input-file rom-filename #:mode 'binary
  (λ (in) (set! rom-contents (port->bytes in))))

(disassemble rom-contents (current-output-port))
