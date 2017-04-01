
; Brainfuck interpreter. Whoo!

(use extras)

(load "src/utils.scm")
(load "src/oop.scm")

(define DEFAULT-STACK-SIZE 30000)

(define-record-type :bf-state
    (construct-bf-state cp sp stack)
    bf-state?
    (cp bf-state-cp bf-state-cp-set!)
    (sp bf-state-sp bf-state-sp-set!)
    (stack bf-state-stack bf-state-stack-set!)
)

(define (make-bf-state stack-size)
    (when (not stack-size) (set! stack-size DEFAULT-STACK-SIZE))
    (construct-bf-state 0 0 (make-vector stack-size 0))
)


(define-record-type :bf-parser
    (construct-bf-parser text text-index)
    bf-parser?
    (text bf-state-text)
    (text-index bf-state-text-index bf-state-text-index-set!)
)

(define (make-bf-parser text)
    (construct-bf-parser text 0)
)



(define (bf-parser-parse parser)
    (define text (bf-parser-text parser))
    (define index (bf-parser-index parser))
    (if (< index (string-length text))
        (begin
            (define c (string-ref text index))
            (case c
                ((#\+ #\- #\< #\> #\. #\,) (bf-op c))
                ((#\[) )
            )
        )
        '()
    )
)

(define (bf-parse line)
    (define parser (make-bf-parser line))
    (bf-parser-parse parser)
)


(define (bf-eval code state)
    3
)



(display-line "Program start. Enter \"exit\" to exit.")
(let loop
    (
        (ok #t)
        (state (make-bf-state #f))
    )
    (define line (read-line))
    (if (equal? line "exit")
        (void)
        (begin
            (display-line "Line: " line)
            (define code (bf-parse line))
            (define result (bf-eval code state))
            (display-line "Result: " result)
            (loop ok)
        )
    )
)
(display-line "Program end.")

