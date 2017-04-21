
; Brainfuck interpreter. Whoo!

(use extras)
(use irregex)

(load "src/utils.scm")
(load "src/lib/oop.scm")
(import oop)



(define DEFAULT-STACK-SIZE 30000)
(define DEFAULT-STACK-CHUNK-SIZE 1000)


(define (make-bf-state)
    (define stack-size DEFAULT-STACK-SIZE)
    (define cp 0)
    (define sp 0)
    (define stack (make-vector stack-size 0))
    (define (cell-dec cell-value)
        (modulo (- cell-value 1) 256)
    )
    (define (cell-inc cell-value)
        (modulo (+ cell-value 1) 256)
    )
    (make-object self
        (method ('cp) cp)
        (method ('cp= val) (set! cp val))
        (method ('sp) sp)
        (method ('sp= val) (set! sp val))
        (method ('stack) stack)
        (method ('<)
            (set! sp (- sp 1))
            (when (< sp 0)
                (set! sp (+ sp DEFAULT-STACK-CHUNK-SIZE))
                (set! stack-size (+ stack-size DEFAULT-STACK-CHUNK-SIZE))
                (vector-resize stack stack-size)
            )
        )
        (method ('>)
            (set! sp (+ sp 1))
            (when (>= sp stack-size)
                (set! stack-size (+ stack-size DEFAULT-STACK-CHUNK-SIZE))
                (vector-resize stack stack-size)
            )
        )
        (method ('-)
            (vector-set! stack sp (cell-dec (vector-ref stack sp)))
        )
        (method ('+)
            (vector-set! stack sp (cell-inc (vector-ref stack sp)))
        )
    )
)


(define lexer-token-rx
    (irregex '
        (or
            (=> bf-op (* ("+-<>.,")))
            (=> bl-op ("()$:@="))
            (=> space (+ space))
            (=> number (+ digit))
            (=> string (: #\" (*? (or (: #\\ any) any)) #\"))
            (=> comment (: ";" (*? any) eol))
            (=> name (:(+(/ "azAZ__"))(*(/ "09azAZ__"))))
        )
    )
)

(define (lexer-find-match-name match)
    (let loop
        ((pairs (irregex-names lexer-token-rx)))
        (if (pair? pairs)
            (begin
                (define pair (car pairs))
                (define name (car pair))
                ; (define index (cdr pair))
                (if (irregex-match-substring match name)
                    name
                    (loop (cdr pairs))
                )
            )
            'unknown
        )
    )
)

(define (make-token token-string token-name)
    (make-object self
        (method ('string) token-string)
        (method ('name) token-name)
    )
)

(define (make-bf-lexer text)

    (define text-index 0)
    (define token (make-token "" #f))

    (define lexer (make-object self
        (method ('tokens) tokens)
        (method ('original-tokens) original-tokens)
        (method ('token) token)
        (method ('get-token)
            (define match (irregex-search lexer-token-rx text text-index))
            (define token-string "")
            (define token-name 'unknown)
            (when (irregex-match-data? match)
                (set! token-string (irregex-match-substring match))
                (set! token-name (lexer-find-match-name match))
                (set! text-index (irregex-match-end-index match))
            )
            (set! token (make-token token-string token-name))
            token
        )
    ))
    (lexer 'get-token)
    lexer
)

(define (make-term term-type term-value)
    (define token #f)
    (make-object self
        (method ('type) term-type)
        (method ('value) term-value)
        (method ('set-token! new_token) (set! token new_token))
        (method ('token) token)
        (method ('push! value) (set! term-value (cons value term-value)))
    )
)

(define (make-bf-parser lexer)
    (define terms '())
    (define cur-term #f)
    (make-object self
        (method ('push-cur-term!)
            (when cur-term
                (set! terms (cons cur-term terms))
                (set! cur-term #f)
            )
        )
        (method ('parse)
            (self 'parse-step!)
            (self 'push-cur-term!)
            (case (length terms)
                ((0) (self 'make-term 'noop #f))
                ((1) (car terms))
                (else (self 'make-term 'concat terms))
            )
        )
        (method ('make-term term-type term-value)
            (define term (make-term term-type term-value))
            (term 'set-token! (lexer 'token))
            term
        )
        (method ('parse-step!)
            (define token (lexer 'token))
            (define token-string (token 'string))
            (define token-name (token 'name))
            (define looping #t)
            (case token-name
                (('bf-op)
                    (when
                        (not (and
                            cur-term
                            (equals? (cur-term 'type) 'bf-op)
                        ))
                        (self 'push-cur-term!)
                        (set! cur-term (self 'make-term 'bf-op '()))
                    )
                    (cur-term 'push! (string->symbol token-string))
                )
                (('number)
                    (assert (not cur-term))
                    (set! cur-term (self 'make-term token-name (string->number token-string)))
                )
                (('bl-op)
                    (case token-string
                        (("=" "@" ":" "$")
                            ;; TODO: "$" should be its own case
                            (set! cur-term (self 'make-term 'apply (cur-term . (string->symbol token-string))))
                        )
                        (("(")
                            (void)
                            ; (define subterm (bf-parse ??? ))
                        )
                        ((")")
                            (set! looping #f)
                        )
                        (else
                            (assert #f)
                        )
                    )
                )
                (('name)
                    (assert (not cur-term))
                    (set! cur-term (self 'make-term token-name (string->symbol token-string)))
                )
                (('string)
                    (assert (not cur-term))
                    (set! cur-term (self 'make-term token-name token-string))
                )
                (('comment 'space)
                    (self 'push-cur-term!)
                )
                (else
                    (set! looping #f)
                )
            )
            (lexer 'get-token)
            (when looping (self 'parse-step!))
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

