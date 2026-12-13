;; Usage: scm bin/diary-normalize.scm [--unwrap[=N]] FILE [DEFAULT-YEAR [PREAMBLE-DAY]]
;;
;; Reads a diary text file (like the old Gedanken*.txt) and writes it in
;; the diary's regular format to stdout: every date as DD.MM.YYYY, LF
;; line endings, days sorted. The result is what /diary/import reads
;; and /diary/export writes.
;;
;;   DEFAULT-YEAR  year for dates without one until a date with a year
;;                 appears (later year-less dates follow the year
;;                 before them, moving on when the date goes backwards)
;;   PREAMBLE-DAY  YYYY-MM-DD to file any text before the first date
;;                 under
;;   --unwrap[=N]  join the lines of paragraphs filled at N columns
;;                 (default 70, Emacs' fill-column), so the text wraps
;;                 to the width it is shown in
;;
;; Problems and notes go to stderr; on a problem nothing is written and
;; the exit status is 1. Example:
;;
;;   scm bin/diary-normalize.scm --unwrap Gedanken-2025.txt 2025 2025-08-17 \
;;       > diary-2025.txt

(import (scheme base)
        (scheme file)
        (scheme process-context)
        (scheme write)
        (scm module))
(module-search-path! (cons "src" (module-search-path)))
(import (dabsite diary))

(define (read-file path)
  (call-with-input-file path
    (lambda (in)
      (let loop ((acc '()))
        (let ((s (read-string 65536 in)))
          (if (eof-object? s)
              (apply string-append (reverse acc))
              (loop (cons s acc))))))))

(define (say . xs)
  (for-each (lambda (x) (display x (current-error-port))) xs)
  (newline (current-error-port)))

(define (unwrap-option args)
  ;; -> the fill column of an --unwrap / --unwrap=N among args, or #f
  (let loop ((as args))
    (cond ((null? as) #f)
          ((string=? (car as) "--unwrap") 70)
          ((and (> (string-length (car as)) 9)
                (string=? (substring (car as) 0 9) "--unwrap="))
           (or (string->number (substring (car as) 9 (string-length (car as))))
               (begin (say "--unwrap=N needs a number") (exit 2))))
          (else (loop (cdr as))))))

(define (main all-args)
  (define unwrap (unwrap-option all-args))
  (define args (let loop ((as all-args))
                 (cond ((null? as) '())
                       ((and (>= (string-length (car as)) 8)
                             (string=? (substring (car as) 0 8) "--unwrap"))
                        (loop (cdr as)))
                       (else (cons (car as) (loop (cdr as)))))))
  (unless (<= 1 (length args) 3)
    (say "usage: scm bin/diary-normalize.scm [--unwrap[=N]] FILE"
         " [DEFAULT-YEAR [PREAMBLE-DAY]]")
    (exit 2))
  (let* ((year (and (>= (length args) 2) (string->number (cadr args))))
         (preamble (and (= (length args) 3) (caddr args))))
    (when (and (>= (length args) 2) (not (exact-integer? year)))
      (say "DEFAULT-YEAR must be a number, e.g. 2025")
      (exit 2))
    (when (and preamble (not (valid-iso-date? preamble)))
      (say "PREAMBLE-DAY must be a date like 2025-08-17")
      (exit 2))
    (let* ((r (parse-diary-text (read-file (car args)) year preamble))
           (r (if unwrap (unwrap-parsed r unwrap) r))
           (entries (cdr (assq 'entries r)))
           (errors (cdr (assq 'errors r))))
      (for-each (lambda (m) (say "note: " m)) (cdr (assq 'notes r)))
      (for-each (lambda (m) (say "problem: " m)) errors)
      (cond ((pair? errors) (exit 1))
            (else
             (write-string (format-diary-text entries))
             (say (length entries) " days, "
                  (if (pair? entries) (caar entries) "-") " to "
                  (if (pair? entries)
                      (car (list-ref entries (- (length entries) 1)))
                      "-")))))))

(main (cdr (command-line)))
