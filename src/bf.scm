
; Brainfuck interpreter. Whoo!

(use extras)
(use irregex)

(load "src/utils.scm")
(load "src/lib/oop.scm")
(import oop)



(define DEFAULT-STACK-SIZE 30000)


(define (make-bf-state)
    (define stack-size DEFAULT-STACK-SIZE)
    (define cp 0)
    (define sp 0)
    (define stack (make-vector stack-size 0))
    (make-object self
        (method ('cp) cp)
        (method ('cp= val) (set! cp val))
        (method ('sp) sp)
        (method ('sp= val) (set! sp val))
        (method ('stack) stack)
    )
)

(define lexer-token-rx
    (irregex '
        (or
            (=> symbol ("+-<>.,[]():@$="))
            (=> space (+ space))
            (=> number (+ digit))
            (=> string (: #\" (*? (or (: #\\ any) any)) #\"))
            (=> comment (: ";" (*? any) eol))
            (=> name (:(+(/ "azAZ__"))(*(/ "09azAZ__"))))
        )
    )
)

(define (make-bf-lexer text)
    (define tokens (irregex-extract lexer-token-rx text))
    (define original-tokens tokens)
    (define token "")
    (make-object self
        (method ('tokens) tokens)
        (method ('original-tokens) original-tokens)
        (method ('token) token)
        (method ('get-token)
            (set! token
                (if (pair? tokens)
                    (begin
                        (define token (car tokens))
                        (set! tokens (cdr tokens))
                        token
                    )
                    ""
                )
            )

            #;(if (< text-index (string-length text))
                (begin
                    (define c (string-ref text text-index))
                    (case c
                        ((#\+ #\- #\< #\> #\. #\,) (set! text (string-append text c)))
                        ((#\[)
                            3
                        )
                        (else #f)
                    )
                )
                '()
            )

        )
    )
)

(define (make-bf-parser lexer)
    (define cur-group '())
    (lexer 'get-token)
    (make-object self
        (method ('parse)
            (define token (lexer 'token))
            (lexer 'get-token)
            (if (zero? (string-length token))
                '()
                (case (string-ref token 0)
                    ((#\") 'string)
                    ((#\;) 'comment)
                )
            )
            (string-intersperse (lexer 'original-tokens) " ") ; debuuuuug lol
        )
    )
)


(define (bf-parse line)
    (define lexer (make-bf-lexer line))
    (define parser (make-bf-parser lexer))
    (parser 'parse)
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
            (display-line "Code: " code)
            (define result (bf-eval code state))
            (display-line "Result: " result)
            (loop ok state)
        )
    )
)
(display-line "Program end.")

