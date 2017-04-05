
;; If you modify this file, use ./compile_libs to compile it as a library
;; (Specifically, as lib/oop.import.so)


(module oop
    (make-object method)
    (import scheme chicken (srfi 69))
    (use extras)
    (use srfi-69)

    #;(define (make-object . method-defns)
        (define method-table (alist->hash-table method-defns))
        (lambda (x . args)
            (define method-proc (hash-table-ref method-table x))
            (apply method-proc args)
        )
    )

    (define-syntax make-object
        (syntax-rules ()
            ( (_ self method-defn* ...)
                (begin
                    (define self #f)
                    (define method-table (alist->hash-table (list method-defn* ...)))
                    (set! self
                        (lambda (x . args)
                            (define method-proc (hash-table-ref method-table x))
                            (apply method-proc args)
                        )
                    )
                    self
                )
            )
        )
    )

    (define-syntax method
        (syntax-rules ()
            ( (_ (x arg* ...) val* ...) (cons x (lambda (arg* ...) val* ...)) )
        )
    )

    #;(begin

        ;; Test

        (define (Point x y)
            (make-object self
                (method ('x) x)
                (method ('y) y)
                (method ('sum) (+ x y))
            )
        )

        (define p (Point 10 20))
        (display (p 'x)) (newline)
        (display (p 'y)) (newline)
        (display (p 'sum)) (newline)
    )

)
