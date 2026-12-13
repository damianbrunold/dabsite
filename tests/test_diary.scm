;; Unit tests for (dabsite diary) — the text format and text helpers.

(import (scheme base)
        (scheme process-context)
        (scm module))
(module-search-path! (cons "src" (module-search-path)))

(import (srfi 64)
        (scm test)
        (dabsite diary))

(test-runner-factory scm-test-runner)
(test-begin "diary")

(define (entries r) (cdr (assq 'entries r)))
(define (errors r) (cdr (assq 'errors r)))
(define (notes r) (cdr (assq 'notes r)))

(test-group "dates"
  (test-equal '(1 12 2026) (parse-header-parts "1.12.2026"))
  (test-equal '(1 12 2026) (parse-header-parts "  01.12.2026 "))
  (test-equal '(18 8 #f) (parse-header-parts "18.08."))
  (test-equal '(27 7 #f) (parse-header-parts "27.07"))
  (test-equal '(5 1 #f) (parse-header-parts "5.1."))
  (test-equal '(1 12 2026) (parse-header-parts "2026-12-01"))
  (test-eqv #f (parse-header-parts "1.12.26"))
  (test-eqv #f (parse-header-parts "Am 1.12. war"))
  (test-eqv #f (parse-header-parts "123.4."))
  (test-eqv #f (parse-header-parts ""))
  (test-equal "2026-03-07" (ymd->iso '(2026 3 7)))
  (test-equal "07.03.2026" (ymd->dotted '(2026 3 7)))
  (test-equal '(2024 2 29) (iso->ymd "2024-02-29"))
  (test-eqv #f (iso->ymd "2025-02-29"))
  (test-eqv #f (iso->ymd "2025-13-01"))
  (test-eqv #f (iso->ymd "2025-1-01"))
  (test-assert (valid-iso-date? "2026-12-31"))
  (test-assert (not (valid-iso-date? "today"))))

(test-group "text helpers"
  (test-equal "a\nb\nc" (normalize-newlines "\xFEFF;a\r\nb\rc"))
  (test-equal "a\n\nb" (trim-blank-lines "\n  \na\n\nb\n\n"))
  (test-equal "a\n\nb" (join-texts "a\n" "\nb"))
  (test-equal "b" (join-texts "" "b"))
  (test-equal "14:32\n" (stamp-text "" "14:32"))
  (test-equal "old\n\n14:32\n" (stamp-text "old\n\n" "14:32"))
  (test-equal "old" (strip-dangling-stamp "old\n\n14:32\n"))
  (test-equal "" (strip-dangling-stamp "14:32\n"))
  (test-equal "old\n\n14:32\nnew" (strip-dangling-stamp "old\n\n14:32\nnew"))
  (test-equal '("foo" "bar") (search-terms "  foo  bar "))
  (test-equal '() (search-terms #f)))

(test-group "snippet"
  (test-equal "short text" (diary-snippet "short\ntext" '() 50))
  (test-equal "abcdefghij…" (diary-snippet "abcdefghijklmnop" '() 10))
  (let ((s (diary-snippet (string-append (make-string 100 #\x)
                                         " the needle is here "
                                         (make-string 100 #\y))
                          '("NEEDLE") 60)))
    (test-assert (string? s))
    (test-assert (char=? (string-ref s 0) #\…))))

(test-group "parse: regular file"
  (let ((r (parse-diary-text
            "01.12.2026\n\nFirst day.\nSecond line.\n\n02.12.2026\n\nNext day.\n")))
    (test-equal '() (errors r))
    (test-equal '(("2026-12-01" . "First day.\nSecond line.")
                  ("2026-12-02" . "Next day."))
                (entries r))))

(test-group "parse: CRLF, years taken from the header before"
  (let ((r (parse-diary-text
            "1.1.2026\r\n\r\nNeujahr.\r\n\r\n5.1.\r\n\r\nMontag.\r\n\r\n27.07\r\n\r\nSommer.\r\n")))
    (test-equal '() (errors r))
    (test-equal '("2026-01-01" "2026-01-05" "2026-07-27")
                (map car (entries r)))
    (test-equal "Montag." (cdr (assoc "2026-01-05" (entries r))))))

(test-group "parse: default year and year rollover"
  (let ((r (parse-diary-text "29.12.\n\nAlt.\n\n02.01.\n\nNeu.\n" 2025)))
    (test-equal '() (errors r))
    (test-equal '("2025-12-29" "2026-01-02") (map car (entries r)))))

(test-group "parse: no year at all is an error"
  (let ((r (parse-diary-text "18.08.\n\nText.\n")))
    (test-equal 1 (length (errors r)))
    (test-equal '() (entries r))))

(test-group "parse: invalid date"
  (let ((r (parse-diary-text "31.02.2026\n\nText.\n")))
    (test-equal 1 (length (errors r)))))

(test-group "parse: text before the first date"
  (let ((r (parse-diary-text "Vorwort.\n\n18.08.2025\n\nText.\n")))
    (test-equal 1 (length (errors r))))
  (let ((r (parse-diary-text "Vorwort.\n\n18.08.\n\nText.\n" 2025 "2025-08-17")))
    (test-equal '() (errors r))
    (test-equal '(("2025-08-17" . "Vorwort.") ("2025-08-18" . "Text."))
                (entries r))
    (test-equal 1 (length (notes r)))))

(test-group "parse: dates inside paragraphs stay text"
  (let ((r (parse-diary-text
            "01.12.2026\n\nTermin am\n3.12.\nbestätigt.\n\nAbsatz.\n")))
    (test-equal '() (errors r))
    (test-equal 1 (length (entries r)))
    (test-equal "Termin am\n3.12.\nbestätigt.\n\nAbsatz."
                (cdar (entries r)))))

(test-group "parse: repeated day is joined, empty day dropped"
  (let ((r (parse-diary-text
            "01.12.2026\n\nEins.\n\n02.12.2026\n\n01.12.2026\n\nZwei.\n")))
    (test-equal '(("2026-12-01" . "Eins.\n\nZwei.")) (entries r))
    ;; "comes after 02.12.2026" and "were joined"
    (test-equal 2 (length (notes r)))))

(test-group "format and round trip"
  (let* ((es '(("2026-12-01" . "First.\n\nSecond paragraph.")
               ("2026-12-02" . "Next.")))
         (text (format-diary-text es)))
    (test-equal
     "01.12.2026\n\nFirst.\n\nSecond paragraph.\n\n02.12.2026\n\nNext.\n"
     text)
    (test-equal es (entries (parse-diary-text text))))
  (test-equal "" (format-diary-text '())))

(test-end "diary")
