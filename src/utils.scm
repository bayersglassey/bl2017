
(use extras)

(define (display-line . xs)
    (for-each display xs)
    (newline)
)

(define (display-lines lines)
    (for-each
    (lambda (line) (display-line line))
        lines
    )
)
