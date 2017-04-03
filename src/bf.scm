
; Brainfuck interpreter. Whoo!

(use extras)

(load "src/utils.scm")
(load "src/lib/oop.scm")
(import oop)




(define DEFAULT-STACK-SIZE 30000)


(define (make-bf-state)
    (define stack-size DEFAULT-STACK-SIZE)
    (define cp 0)
    (define sp 0)
    (define stack (make-vector stack-size 0))
    (make-object
        (method ('cp) cp)
        (method ('cp= val) (set! cp val))
        (method ('sp) sp)
        (method ('sp= val) (set! sp val))
        (method ('stack) stack)
    )
)


(define (make-bf-parser text)
    (define text-index 0)
    (make-object
        (method ('text) text)
        (method ('text-index) text-index)
        (method ('text-index= val) (set! text-index val))
        (method ('parse) 4)
        #;(method ('parse)
            (if (< text-index (string-length text))
                (begin
                    (define c (string-ref text text-index))
                    (case c
                        ((#\+ #\- #\< #\> #\. #\,) (bf-op c))
                        ((#\[) )
                    )
                )
                '()
            )
        )
    )
)


(define (bf-parse line)
    (define parser (make-bf-parser line))
    (parser'parse)
)


(define (bf-eval code state)
    3
)



(display-line "Program start. Enter \"exit\" to exit.")
(let loop
    (
        (ok #t)
        (state (make-bf-state))
    )
    (define line (read-line))
    (if (equal? line "exit")
        (void)
        (begin
            (display-line "Line: " line)
            (define code (bf-parse line))
            (define result (bf-eval code state))
            (display-line "Result: " result)
            (loop ok state)
        )
    )
)
(display-line "Program end.")

