(splicing-local
  ((define reg*.name.8 '#(rax rcx rdx rbx rsp rbp rsi rdi r8  r9  r10  r11  r12  r13  r14  r15))
   (define reg*.name.4 '#(eax ecx edx ebx esp ebp esi edi r8d r9d r10d r11d r12d r13d r14d r15d))
   (define reg*.name.2 '#(ax  cx  dx  bx  sp  bp  si  di  r8w r9w r10w r11w r12w r13w r14w r15w))
   (define reg*.name.1 '#(al  cl  dl  bl  spl bpl sil dil r8b r9b r10b r11b r12b r13b r14b r15b))
   (define (reg-width-name r w)
     (vector-ref (case w ((8) reg*.name.8) ((4) reg*.name.4) ((2) reg*.name.2) ((1) reg*.name.1))
                 (reg-index r))))
  (define reg*.x86-64
    (mlet ((index -1))
      (vector-map (lambda (name) (set! index (+ index 1)) (reg name index)) reg*.name.8)))

  (define (asm:x86-64:log)
    (mlet ((pending* '()) (i* '()))
      (case-lambda
        (() (if (null? pending*)
                i*
                (let ((new* (append i* (reverse pending*))))
                  (set! pending* '())
                  (set! i* new*)
                  new*)))
        ((op . r*) (set! pending* (cons (cons op r*) pending*))))))

  (define (asm:x86-64:att out)
    (define (emit line) (display line out))
    (define (Reg x w) (string-append "%" (symbol->string (reg-width-name x w))))
    (define (Label x) (symbol->string (label-name x)))
    (define (Rand x w)
      (cond ((reg? x) (Reg x w))
            ((label? x) (Label x))
            ((integer? x) (string-append "$" (number->string (s64 x))))
            ((maddr? x)
             (let ((b (maddr-base x)) (d (maddr-disp x)) (i (maddr-index x)) (s (maddr-shift x)))
               (if (label? d)
                   (let ((d (Label d)))
                     (string-append
                       (if (eqv? i 0) d (string-append d (if (< i 0) "" "+") (number->string i)))
                       "(" (Reg b 8) ")"))
                   (string-append
                     (cond ((eqv? d 0)   "")
                           ((integer? d) (number->string d))
                           (else         (mistake "invalid maddr displacement" x)))
                     "(" (if (eqv? b 0) "" (Reg b 8))
                     (if (eqv? i 0) "" (string-append
                                         "," (Reg i 8)
                                         (if (= s 0) "" (string-append
                                                          "," (number->string (bitwise-asl 1 s))))))
                     ")"))))
            ((reloc? x) (mistake "asm:x86-64:att does not support relocation" x))
            (else (mistake "not an operand" x))))
    (define Instruction
      (case-lambda
        ((op) (emit (string-append " " op "\n")))
        ((op . rand*) (emit (string-append " " op " " (string-join* "," rand*) "\n")))))
    (define (fail* x*) (mistake "invalid x86-64 instruction" x*))
    (define (fail . x*) (fail* x*))
    (case-lambda
      ((op) (case op
              ((clc ret syscall sysret) (Instruction (symbol->string op)))
              (else (fail op))))
      ((op r1) (case op
                 ((label) (emit (string-append r1 ":\n")))
                 ((jmp)   (emit (string-append " jmp" (if (label? r1) " " " *") (Rand r1 8) "\n")))
                 ((call)  (emit (string-append " call" (if (label? r1) " " " *") (Rand r1 8) "\n")))
                 ((bytes)
                  (define (ascii? end) (let loop ((i (- end 1))) (and (<= 32 (bytes-ref r1 i) 126)
                                                                      (or (= i 0) (loop (- i 1))))))
                  (let ((len (bytes-length r1)))
                    (cond ((= len 0) (void))
                          ((and (< 1 len) (= (bytes-ref r1 (- len 1)) 0) (ascii? (- len 1)))
                           (emit (string-append " .asciz \"" (bytes-copy r1 0 (- len 1)) "\"\n")))
                          ((ascii? len) (emit (string-append " .ascii \"" r1 "\"\n")))
                          (else (emit (string-append
                                        " .byte " (string-join*
                                                    "," (map number->string (bytes->list r1)))
                                        "\n"))))))
                 ((zero) (emit (string-append " .zero " (number->string r1) "\n")))
                 (else (fail op r1))))
      ((op r1 r2)
       (let ((fail (lambda () (fail op r1 r2))))
         (case op
           ((setcc) (Instruction (string-append "set" (symbol->string r1)) (Rand r2 1)))
           ((jcc)   (Instruction (string-append "j" (symbol->string r1)) (Rand r2 8)))
           ((inc dec neg not mul push pop)
            (case r1
              ((8) (Instruction (string-append (symbol->string op) "q") (Rand r2 8)))
              (else (fail))))
           (else (fail)))))
      ((op r1 r2 r3)
       (let ((fail (lambda () (fail op r1 r2 r3))))
         (case op
           ((mov) (case r1
                    ((abs8)  (Instruction "movabsq" (Rand r3 8) (Rand r2 8)))
                    ((8)     (Instruction "movq"    (Rand r3 8) (Rand r2 8)))
                    ((4)     (Instruction "movl"    (Rand r3 4) (Rand r2 4)))
                    ((2)     (Instruction "movw"    (Rand r3 2) (Rand r2 2)))
                    ((1)     (Instruction "movb"    (Rand r3 1) (Rand r2 1)))
                    ((zx2-4) (Instruction "movzwl"  (Rand r3 2) (Rand r2 4)))
                    ((zx1-4) (Instruction "movzbl"  (Rand r3 1) (Rand r2 4)))
                    (else (fail))))
           ((test) (case r1
                     ((8) (Instruction "testq" (Rand r3 8) (Rand r2 8)))
                     ((4) (Instruction "testl" (Rand r3 4) (Rand r2 4)))
                     ((1) (Instruction "testb" (Rand r3 1) (Rand r2 1)))
                     (else (fail))))
           ((and xor)
            (case r1
              ((8) (Instruction (string-append (symbol->string op) "q") (Rand r3 8) (Rand r2 8)))
              ((4) (Instruction (string-append (symbol->string op) "l") (Rand r3 4) (Rand r2 4)))
              (else (fail))))
           ((lea cmp or adc sbb add sub imul)
            (case r1
              ((8) (Instruction (string-append (symbol->string op) "q") (Rand r3 8) (Rand r2 8)))
              (else (fail))))
           ((sal sar shr)
            (let ((r3 (if (eqv? r3 'rcx) 'cl r3)))
              (case r1
                ((8) (Instruction (string-append (symbol->string op) "q") (Rand r3 8) (Rand r2 8)))
                (else (fail)))))
           ((lock-cmpxchg) (case r1
                             ((8) (Instruction "lock cmpxchgq" (Rand r3 8) (Rand r2 8)))
                             (else (fail))))
           (else (fail)))))
      ((op r1 r2 r3 r4)
       (let ((fail (lambda () (fail op r1 r2 r3 r4))))
         (case op
           ((cmov) (case r2
                     ((8) (Instruction (string-append "cmov" (symbol->string r1) "q") (Rand r4 8) (Rand r3 8)))
                     (else (fail))))
           (else (fail)))))
      (x* (fail* x*)))))

;; TODO: see notes in compiler/x86-64.scm
