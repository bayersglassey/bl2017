
;; If you modify this file, use ./compile_libs to compile it as a library
;; (Specifically, as lib/oop.import.so)


(module oop
    (make-object method)
    (import scheme chicken (srfi 69))
    (use extras)
    (use srfi-69)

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

)
