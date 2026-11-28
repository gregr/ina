(define (label-pretty x) (list 'label (label-name x)))
(define-record-type label-pretty make-label label?
  label-name (label-pos set-label-pos!))
(define (label name) (make-label name #f))

(define (reg-pretty x) (list 'reg (reg-name x)))
(define-record-type reg-pretty reg reg?
  reg-name reg-index)

(define (maddr-pretty x) (list 'maddr (maddr-base x) (maddr-disp x) (maddr-index x) (maddr-shift x)))
(define-record-type maddr-pretty maddr maddr?
  maddr-base maddr-disp maddr-index maddr-shift)

(define-record-type 'reloc make-reloc reloc?
  (reloc-pos set-reloc-pos!))

(splicing-let ((2^63 #x8000000000000000)
               (2^64 #x10000000000000000)
               (2^31 #x80000000)
               (2^32 #x100000000)
               (2^15 #x8000)
               (2^16 #x10000)
               (2^7 #x80)
               (2^8 #x100))
  (define s64-min (- 2^63))
  (define s64-max (- 2^63 1))
  (define u64-max (- 2^64 1))
  (define (u64 x) (bitwise-and x u64-max))
  (define (s64 x) (let ((x (u64 x))) (if (< x 2^63) x (- x 2^64))))
  (define s32-min (- 2^31))
  (define s32-max (- 2^31 1))
  (define u32-max (- 2^32 1))
  (define (u32 x) (bitwise-and x u32-max))
  (define (s32 x) (let ((x (u32 x))) (if (< x 2^31) x (- x 2^32))))
  (define s16-min (- 2^15))
  (define s16-max (- 2^15 1))
  (define u16-max (- 2^16 1))
  (define (u16 x) (bitwise-and x u16-max))
  (define (s16 x) (let ((x (u16 x))) (if (< x 2^15) x (- x 2^16))))
  (define s8-min (- 2^7))
  (define s8-max (- 2^7 1))
  (define u8-max (- 2^8 1))
  (define (u8 x) (bitwise-and x u8-max))
  (define (s8 x) (let ((x (u8 x))) (if (< x 2^7) x (- x 2^8)))))
