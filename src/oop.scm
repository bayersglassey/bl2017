
(use extras)


(define (make-object . method-defns)
    (define method-table (alist->hash-table method-defns))
    (lambda (x . args)
        (define method-proc (hash-table-ref method-table x))
        (apply method-proc args)
    )
)

(define-syntax method
    (syntax-rules ()
        ( (_ (x arg* ...) val) (cons x (lambda (arg* ...) val)) )
    )
)

