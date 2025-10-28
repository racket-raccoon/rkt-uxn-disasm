#lang racket

(provide disassemble byte->opcode)

;; {k} {r} {2} {     opcode      }
;; [ ] [ ] [ ] [ ] [ ] [ ] [ ] [ ]

(require (for-syntax racket/syntax))
(define-syntax (define-mode-predicate stx)
  (syntax-case stx ()
    [(_ name mask)
     (with-syntax ([func-id (format-id stx "~a-mode?" #'name)]
                   [mask-id (format-id stx "~a-mode-mask" #'name)])
       #'(begin
           (define mask-id mask)
           (define (func-id b)
             (not (zero? (bitwise-and b mask-id))))))]))

(define-mode-predicate keep   #b10000000)
(define-mode-predicate return #b01000000)
(define-mode-predicate short  #b00100000)

(define opcode-mask
  (bitwise-not (bitwise-ior keep-mode-mask return-mode-mask short-mode-mask)))

(define (fetch-opcode b)
  (bitwise-and b opcode-mask))

(define modeless-opcodes
  (hash
   #x00 "BRK"
   #x20 "JCI"
   #x40 "JMI"
   #x60 "JSI"))

(define opcodes
  (hash
   #x00 "LIT"
   #x01 "INC"
   #x02 "POP"
   #x03 "NIP"
   #x04 "SWP"
   #x05 "ROT"
   #x06 "DUP"
   #x07 "OVR"
   #x08 "EQU"
   #x09 "NEQ"
   #x0a "GTH"
   #x0b "LTH"
   #x0c "JMP"
   #x0d "JCN"
   #x0e "JSR"
   #x0f "STH"
   #x10 "LDZ"
   #x11 "STZ"
   #x12 "LDR"
   #x13 "STR"
   #x14 "LDA"
   #x15 "STA"
   #x16 "DEI"
   #x17 "DEO"
   #x18 "ADD"
   #x19 "SUB"
   #x1a "MUL"
   #x1b "DIV"
   #x1c "AND"
   #x1d "ORA"
   #x1e "EOR"
   #x1f "SFT"))

(define (byte->opcode b)
  (if (hash-has-key? modeless-opcodes b)
      (hash-ref modeless-opcodes b)
      (let* ([keep   (if (keep-mode? b)   "k" "")]
             [short  (if (short-mode? b)  "2" "")]
             [return (if (return-mode? b) "r" "")]
             [opcode (fetch-opcode b)]
             [opcode (hash-ref opcodes opcode)])
        (if (string=? opcode "LIT") ;; *special* always in keep mode!
            (string-append opcode short return)
            (string-append opcode short keep return)))))

(define (operand->string operand)
  (let ([operand (map (λ (x) (~r x #:base 16 #:min-width 2 #:pad-string "0")) operand)])
    (apply string-append operand)))

(define (make-signed-short high low)
  (define result (bitwise-ior (arithmetic-shift high 8) low))
  (define mask (arithmetic-shift 1 15))
  (if (zero? (bitwise-and result mask)) ;; the most significant bit is 0
      result
      (- result #x10000)))

(define (disassemble rom out)
  ;; first pass
  (define-values (prog labels)
    (let loop ([i 0][prog (hash)][labels empty])
      (if (>= i (bytes-length rom))
          (values prog (list->vector (reverse labels)))
          (let* ([byte (bytes-ref rom i)][opcode (byte->opcode byte)])
            (cond
              [(string=? opcode "LIT2")
               (define operand (list (bytes-ref rom (add1 i)) (bytes-ref rom (+ i 2))))
               (loop (+ i 3) (hash-set prog (+ #x100 i) (format "#~a" (operand->string operand))) labels)]
              [(string=? opcode "LIT")
               (define operand (list (bytes-ref rom (add1 i))))
               (loop (+ i 2) (hash-set prog (+ #x100 i) (format "#~a" (operand->string operand))) labels)]
              [(string=? opcode "JCI")
               (define offset (make-signed-short (bytes-ref rom (add1 i)) (bytes-ref rom (+ i 2))))
               (define label (format "label~a" (length labels)))
               (loop (+ i 3) (hash-set prog (+ #x100 i) (format "?~a" label)) (cons (+ #x100 i 3 offset) labels))]
              [(string=? opcode "JMI")
               (define offset (make-signed-short (bytes-ref rom (add1 i)) (bytes-ref rom (+ i 2))))
               (define label (format "label~a" (length labels)))
               (loop (+ i 3) (hash-set prog (+ #x100 i) (format "!~a" label)) (cons (+ #x100 i 3 offset) labels))]
              [(string=? opcode "JSI")
               (define offset (make-signed-short (bytes-ref rom (add1 i)) (bytes-ref rom (+ i 2))))
               (define label (format "label~a" (length labels)))
               (loop (+ i 3) (hash-set prog (+ #x100 i) label) (cons (+ #x100 i 3 offset) labels))]
              [else (loop (add1 i) (hash-set prog (+ #x100 i) opcode) labels)])))))
   ;(for ([i (in-naturals)]
   ;      [v (in-vector labels)])
   ;  (printf "~a\t->\t0x~a\n" i (number->string v 16)))
  ;; second pass
  (for ([ptr (in-inclusive-range #x100 #xFFFF)])
    (define label (vector-member ptr labels))
    (define code (hash-ref prog ptr ""))
    (when (or label (non-empty-string? code))
      (fprintf out "|~a " (~r ptr #:base 16 #:min-width 2 #:pad-string "0"))
      (for ([i (in-naturals)] ; more than one label for the same address possible
            [v (in-vector labels)])
        (when (= ptr v) (fprintf out "@label~a " i)))
      (when (non-empty-string? code) (display code out))
      (display "\n" out))))

(module+ test
  (require rackunit)
  
  (test-case "make-signed-short"
             (check-equal? (make-signed-short #x00 #x00) 0)
             (check-equal? (make-signed-short #x7F #xFF) 32767)
             (check-equal? (make-signed-short #x80 #x00) -32768)))
