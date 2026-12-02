(splicing-local
  ((define-syntax define-case-type-k
     (syntax-rules-simple
       ((_ X-case tag=>desc)
        (...
          (define-syntax X-case
            (let ((t=>d (map (lambda (entry) (let ((entry (syntax->list entry)))
                                               (cons (syntax->datum (car entry)) (cdr entry))))
                             (syntax->list #'tag=>desc))))
              (lambda (stx)
                (syntax-case-simple stx
                  ((self scrutinee . clause*)
                   (let ((t=>d (map (lambda (entry)
                                      (let ((entry (syntax->list entry)))
                                        (cons (syntax->datum (car entry)) (cdr entry))))
                                    (syntax->list #'tag=>desc))))
                     #`(let ((q scrutinee))
                         #,(let loop ((clause* #'clause*))
                             (syntax-case-simple clause*
                               ((((tag param ...) . body) . clause*)
                                (alist-ref/k
                                  t=>d (syntax->datum #'tag)
                                  (lambda () (mistake #'self "invalid case tag" #'(tag param ...)))
                                  (lambda (desc)
                                    (unless (= (length (syntax->list #'(param ...)))
                                               (length (syntax->list (car desc))))
                                      (mistake #'self "incorrect case parameter count"
                                               #'(tag param ...)))
                                    (let ((? (cadr desc)) (destruct (caddr desc)))
                                      #`(if (#,? q)
                                            (#,destruct (lambda (param ...) . body) q)
                                            #,(loop #'clause*))))))
                               (() #'(mistake #'self "no matching case" q))
                               (((y . body)) (identifier? #'y) #'(let ((y q)) . body)))))))))))))
       ((_ X-case tag=>desc (construct field ...) . cc*)
        (begin
          (splicing-local
            ((define-record-type (lambda (x) (list 'construct (field x) ...)) construct ?
               field ...))
            (define construct construct)
            (define ? ?)
            (define (destruct f x) (f (field x) ...)))
          (define-case-type-k X-case ((construct (field ...) ? destruct) . tag=>desc) . cc*))))))
  (define-syntax-rule
    (define-case-type X-case (construct field ...) ...)
    (define-case-type-k X-case () (construct field ...) ...)))
