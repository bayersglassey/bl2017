(use extras)

(
    let mainloop ()

    (display "> ")
    (define line (read-line))
    (display (string-append line "\n"))

    (define quit (equal? line "exit"))

    (if quit 0 (mainloop))

)