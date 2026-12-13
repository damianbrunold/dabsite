(define-library (dabsite diary)
  (import (scheme base)
          (scheme char)
          (only (srfi 1) filter iota)
          (srfi 13)
          (srfi 14)
          (scm database postgres)
          (scm html builder)
          (scm net http forms)
          (scm net http multipart)
          (scm net http request)
          (except (scm net http response) html-response)
          (scm net http route)
          (dabsite auth)
          (dabsite db)
          (dabsite util)
          (dabsite views))
  (export install-diary-routes!
          ;; exposed for tests and bin/diary-normalize.scm
          diary-snippet
          format-diary-text
          iso->ymd
          join-texts
          normalize-newlines
          parse-diary-text
          parse-header-parts
          search-terms
          stamp-text
          strip-dangling-stamp
          trim-blank-lines
          valid-iso-date?
          ymd->dotted
          ymd->iso)
  (begin

    ;; ============================================================
    ;; The diary keeps one plain-text entry per day. Its text file
    ;; format (what export writes and import reads) is the one the
    ;; Gedanken*.txt files used, with the dates made regular:
    ;;
    ;;     01.12.2026
    ;;
    ;;     first paragraph ...
    ;;
    ;;     02.12.2026
    ;;     ...
    ;;
    ;; A date line counts as a header only between blank lines (or at
    ;; the start/end of the file), so a date inside a paragraph stays
    ;; text. On import, dates may also be written D.M.YYYY, YYYY-MM-DD
    ;; or without a year (D.M. / D.M): those take the year of the
    ;; previous header, moving to the next year when the date goes
    ;; backwards, or a default year given for the file.
    ;; ============================================================

    ;; ---- dates ----

    (define (pad2 n)
      (if (< n 10) (string-append "0" (number->string n)) (number->string n)))

    (define (leap? y)
      (and (= 0 (modulo y 4))
           (or (not (= 0 (modulo y 100))) (= 0 (modulo y 400)))))

    (define (days-in-month y m)
      (case m
        ((1 3 5 7 8 10 12) 31)
        ((4 6 9 11) 30)
        (else (if (leap? y) 29 28))))

    (define (valid-ymd? y m d)
      (and (<= 1 y 9999) (<= 1 m 12) (<= 1 d (days-in-month y m))))

    (define (ymd->iso ymd)
      (let ((y (car ymd)))
        (string-append (string-pad (number->string y) 4 #\0)
                       "-"
                       (pad2 (cadr ymd))
                       "-"
                       (pad2 (caddr ymd)))))

    (define (ymd->dotted ymd)
      (string-append (pad2 (caddr ymd))
                     "."
                     (pad2 (cadr ymd))
                     "."
                     (string-pad (number->string (car ymd)) 4 #\0)))

    (define (all-digits? s)
      (and (> (string-length s) 0) (string-every char-numeric? s)))

    (define (iso->ymd s)
      ;; "YYYY-MM-DD" -> (y m d), or #f unless a valid date.
      (and (string? s)
           (= (string-length s) 10)
           (char=? (string-ref s 4) #\-)
           (char=? (string-ref s 7) #\-)
           (let ((ys (substring s 0 4))
                 (ms (substring s 5 7))
                 (ds (substring s 8 10)))
             (and (all-digits? ys)
                  (all-digits? ms)
                  (all-digits? ds)
                  (let ((y (string->number ys))
                        (m (string->number ms))
                        (d (string->number ds)))
                    (and (valid-ymd? y m d) (list y m d)))))))

    (define (valid-iso-date? s) (and (iso->ymd s) #t))

    (define (ymd-key ymd)
      (+ (* 10000 (car ymd)) (* 100 (cadr ymd)) (caddr ymd)))

    ;; Splits "1.12.2026" into ("1" "." "12" "." "2026"): runs of digits
    ;; and single other characters.
    (define (date-tokens s)
      (let loop ((i 0) (acc '()))
        (cond ((= i (string-length s)) (reverse acc))
              ((char-numeric? (string-ref s i))
               (let run ((j i))
                 (if (and (< j (string-length s))
                          (char-numeric? (string-ref s j)))
                     (run (+ j 1))
                     (loop j (cons (substring s i j) acc)))))
              (else (loop (+ i 1) (cons (string (string-ref s i)) acc))))))

    (define (short-num? t) (and (all-digits? t) (<= 1 (string-length t) 2)))

    (define (parse-header-parts line)
      "A line that looks like a date header -> (day month year-or-#f) as
       numbers, not yet checked for validity; #f for any other line.
       Accepts D.M.YYYY, D.M., D.M and YYYY-MM-DD (surrounding blanks
       ignored)."
      (let ((ts (date-tokens (string-trim-both line))))
        (cond ((and (= (length ts) 5)
                    (short-num? (list-ref ts 0))
                    (equal? (list-ref ts 1) ".")
                    (short-num? (list-ref ts 2))
                    (equal? (list-ref ts 3) ".")
                    (all-digits? (list-ref ts 4))
                    (= (string-length (list-ref ts 4)) 4))
               (list (string->number (list-ref ts 0))
                     (string->number (list-ref ts 2))
                     (string->number (list-ref ts 4))))
              ((and (<= 3 (length ts) 4)
                    (short-num? (list-ref ts 0))
                    (equal? (list-ref ts 1) ".")
                    (short-num? (list-ref ts 2))
                    (or (= (length ts) 3) (equal? (list-ref ts 3) ".")))
               (list (string->number (list-ref ts 0))
                     (string->number (list-ref ts 2))
                     #f))
              ((and (= (length ts) 5)
                    (all-digits? (list-ref ts 0))
                    (= (string-length (list-ref ts 0)) 4)
                    (equal? (list-ref ts 1) "-")
                    (all-digits? (list-ref ts 2))
                    (= (string-length (list-ref ts 2)) 2)
                    (equal? (list-ref ts 3) "-")
                    (all-digits? (list-ref ts 4))
                    (= (string-length (list-ref ts 4)) 2))
               (list (string->number (list-ref ts 4))
                     (string->number (list-ref ts 2))
                     (string->number (list-ref ts 0))))
              (else #f))))

    ;; ---- text helpers ----

    (define (normalize-newlines s)
      "Drops a leading byte-order mark and turns CRLF and CR into LF."
      (let* ((s (if (and (> (string-length s) 0)
                         (char=? (string-ref s 0) #\xFEFF))
                    (substring s 1 (string-length s))
                    s))
             (out (open-output-string)))
        (let loop ((i 0))
          (cond ((= i (string-length s)) (get-output-string out))
                ((char=? (string-ref s i) #\return)
                 (write-char #\newline out)
                 (loop (if (and (< (+ i 1) (string-length s))
                                (char=? (string-ref s (+ i 1)) #\newline))
                           (+ i 2)
                           (+ i 1))))
                (else (write-char (string-ref s i) out) (loop (+ i 1)))))))

    (define (split-lines s)
      ;; Keeps empty lines; "a\n" is ("a" "").
      (let loop ((i 0) (start 0) (acc '()))
        (cond ((= i (string-length s))
               (reverse (cons (substring s start i) acc)))
              ((char=? (string-ref s i) #\newline)
               (loop (+ i 1) (+ i 1) (cons (substring s start i) acc)))
              (else (loop (+ i 1) start acc)))))

    (define (blank? line) (string=? (string-trim-both line) ""))

    (define (trim-blank-line-list lines)
      (let* ((front (let loop ((ls lines))
                      (if (and (pair? ls) (blank? (car ls)))
                          (loop (cdr ls))
                          ls)))
             (back (let loop ((ls (reverse front)))
                     (if (and (pair? ls) (blank? (car ls)))
                         (loop (cdr ls))
                         ls))))
        (reverse back)))

    (define (trim-blank-lines s)
      "Drops blank lines at the start and end of s (and the final
       newline); the lines in between stay as they are."
      (string-join (trim-blank-line-list (split-lines (normalize-newlines s)))
                   "\n"))

    (define (join-texts a b)
      "a and b as paragraphs: a blank line between them unless one is empty."
      (let ((a (trim-blank-lines a))
            (b (trim-blank-lines b)))
        (cond ((string=? a "") b)
              ((string=? b "") a)
              (else (string-append a "\n\n" b)))))

    (define (stamp-line? line)
      ;; "9:05" / "14:32", alone on its line
      (let ((ts (date-tokens (string-trim-both line))))
        (and (= (length ts) 3)
             (short-num? (car ts))
             (equal? (cadr ts) ":")
             (all-digits? (caddr ts))
             (= (string-length (caddr ts)) 2))))

    (define (stamp-text body stamp)
      "body with a new time line (\"HH:MM\") at the end, after a blank
       line, ready for text to be added after it."
      (string-append (join-texts body stamp) "\n"))

    (define (strip-dangling-stamp body)
      "Drops a time line left at the end of body with nothing after it
       (an editor opened with a stamp, then saved without writing)."
      (let
          ((lines (trim-blank-line-list
                   (split-lines (normalize-newlines body)))))
        (if (and (pair? lines)
                 (stamp-line? (list-ref lines (- (length lines) 1))))
            (string-join (trim-blank-line-list
                          (reverse (cdr (reverse lines))))
                         "\n")
            (string-join lines "\n"))))

    ;; ---- parsing and formatting the text file format ----

    (define (merge-entries entries)
      ;; entries: list of (iso . body), any order. The same day twice
      ;; becomes one entry, its texts joined in file order. Sorted by day.
      (let loop ((es entries) (acc '()))
        (cond ((null? es) (sort-entries (reverse acc)))
              (else (let ((hit (assoc (caar es) acc)))
                      (if hit
                          (begin
                            (set-cdr! hit (join-texts (cdr hit) (cdar es)))
                            (loop (cdr es) acc))
                          (loop (cdr es)
                                (cons (cons (caar es) (cdar es)) acc))))))))

    (define (sort-entries entries)
      ;; insertion sort on the ISO day (string order is date order);
      ;; stable, and imports are small and nearly sorted already.
      (let loop ((es entries) (out '()))
        (if (null? es)
            out
            (loop (cdr es)
                  (let ins ((o out))
                    (cond ((null? o) (list (car es)))
                          ((string<? (caar es) (caar o)) (cons (car es) o))
                          (else (cons (car o) (ins (cdr o))))))))))

    (define (parse-diary-text text . opts)
      "Parses the diary text format. Optional arguments: a default year
       for dates without one before the first dated header, and an ISO
       date for any text before the first header. Returns an alist:
       entries -> list of (iso-day . body) sorted by day, one per day
                  (repeated days are joined), empty entries dropped;
       errors  -> list of messages (with line numbers) that make the
                  text unusable;
       notes   -> list of informational messages."
      (let* ((default-year (and (pair? opts) (car opts)))
             (preamble-day (and (pair? opts) (pair? (cdr opts)) (cadr opts)))
             (lines (list->vector (split-lines (normalize-newlines text))))
             (n (vector-length lines))
             (header-at? (lambda (i)
                           (and (parse-header-parts (vector-ref lines i))
                                (or (= i 0)
                                    (blank? (vector-ref lines (- i 1))))
                                (or (= i (- n 1))
                                    (blank? (vector-ref lines (+ i 1)))))))
             (headers (let loop ((i 0) (acc '()))
                        (cond ((= i n) (reverse acc))
                              ((header-at? i) (loop (+ i 1) (cons i acc)))
                              (else (loop (+ i 1) acc)))))
             (errors '())
             (notes '())
             (body-of (lambda (from to)
                        (let loop ((i (- to 1))
                                   (acc '()))
                          (if (< i from)
                              (string-join (trim-blank-line-list acc) "\n")
                              (loop (- i 1)
                                    (cons (vector-ref lines i) acc))))))
             (err! (lambda (m) (set! errors (cons m errors))))
             (line-no (lambda (i)
                        (string-append "line " (number->string (+ i 1))))))
        ;; text before the first header
        (let* ((first (if (pair? headers) (car headers) n))
               (pre (body-of 0 first))
               (pre-entries (cond ((string=? pre "") '())
                                  ((and preamble-day
                                        (valid-iso-date? preamble-day))
                                   (set!
                                    notes
                                    (cons
                                     (string-append
                                      "lines 1-"
                                      (number->string first)
                                      " (before the first date) are filed under "
                                      (ymd->dotted (iso->ymd preamble-day)))
                                     notes))
                                   (list (cons preamble-day pre)))
                                  (else
                                   (err!
                                    (string-append
                                     "lines 1-"
                                     (number->string first)
                                     " come before the first date: give a date"
                                     " for them or put a date line"
                                     " above them"))
                                   '()))))
          ;; the dated entries
          (let loop
              ((hs headers) (year default-year) (prev #f) (acc pre-entries))
            (if (null? hs)
                (let
                    ((entries (merge-entries
                               (filter (lambda (e)
                                         (not (string=? (cdr e) "")))
                                       (reverse acc)))))
                  (when
                      (< (length entries)
                         (length (filter
                                  (lambda (e) (not (string=? (cdr e) "")))
                                  acc)))
                    (set! notes
                          (cons "days that occur more than once were joined"
                                notes)))
                  `((entries . ,entries)
                    (errors . ,(reverse errors))
                    (notes . ,(reverse notes))))
                (let* ((i (car hs))
                       (end (if (pair? (cdr hs)) (cadr hs) n))
                       (parts (parse-header-parts (vector-ref lines i)))
                       (d (car parts))
                       (m (cadr parts))
                       (y (or (caddr parts)
                              (and year
                                   ;; a year-less date before the previous
                                   ;; one has moved on into the next year
                                   (if (and
                                        prev
                                        (<
                                         (+ (* 100 m) d)
                                         (+ (* 100 (cadr prev))
                                            (caddr prev))))
                                       (+ year 1)
                                       year)))))
                  (cond ((not y)
                         (err! (string-append
                                (line-no i)
                                ": \""
                                (string-trim-both (vector-ref lines i))
                                "\" has no year (give a default year)"))
                         (loop (cdr hs) year prev acc))
                        ((not (valid-ymd? y m d))
                         (err! (string-append
                                (line-no i)
                                ": \""
                                (string-trim-both (vector-ref lines i))
                                "\" is not a valid date"))
                         (loop (cdr hs) year prev acc))
                        (else (let ((ymd (list y m d)))
                                (when
                                    (and prev
                                         (< (ymd-key ymd) (ymd-key prev)))
                                  (set!
                                   notes
                                   (cons
                                    (string-append (line-no i)
                                                   ": "
                                                   (ymd->dotted ymd)
                                                   " comes after "
                                                   (ymd->dotted prev))
                                    notes)))
                                (loop (cdr hs)
                                      y
                                      ymd
                                      (cons
                                       (cons (ymd->iso ymd)
                                             (body-of (+ i 1) end))
                                       acc)))))))))))

    (define (format-diary-text entries)
      "entries: list of (iso-day . body), sorted. The text file format,
       LF line endings."
      (let ((out (open-output-string)))
        (let loop ((es entries) (first? #t))
          (when (pair? es)
            (unless first? (write-string "\n" out))
            (write-string (ymd->dotted (iso->ymd (caar es))) out)
            (write-string "\n\n" out)
            (write-string (trim-blank-lines (cdar es)) out)
            (write-string "\n" out)
            (loop (cdr es) #f)))
        (get-output-string out)))

    ;; ---- search ----

    (define (search-terms q)
      (if (string? q)
          (string-tokenize q (char-set-complement char-set:whitespace))
          '()))

    (define (first-match text terms from)
      ;; -> (pos . len) of the earliest term occurrence at or after from
      (let loop ((ts terms) (best #f))
        (if (null? ts)
            best
            (let ((p (string-contains-ci text (car ts) from)))
              (loop (cdr ts)
                    (if (and p (or (not best) (< p (car best))))
                        (cons p (string-length (car ts)))
                        best))))))

    (define (diary-snippet body terms width)
      "About width characters of body around the first match of any
       term (the start of body without one), on one line."
      (let* ((flat (string-map (lambda (c)
                                 (if (char=? c #\newline) #\space c))
                               body))
             (n (string-length flat))
             (m (first-match flat terms 0))
             (start (if m (max 0 (- (car m) (quotient width 3))) 0))
             ;; begin at a word
             (start (if (= start 0)
                        0
                        (let ((sp (string-index flat #\space start)))
                          (if (and sp (< sp (+ start 20))) (+ sp 1) start))))
             (end (min n (+ start width))))
        (string-append (if (> start 0) "…" "")
                       (substring flat start end)
                       (if (< end n) "…" ""))))

    (define (highlight text terms)
      ;; text as a list of strings and (mark ...) nodes
      (let loop ((i 0) (acc '()))
        (let ((m (and (pair? terms) (first-match text terms i))))
          (if (not m)
              (reverse (cons (substring text i (string-length text)) acc))
              (let ((p (car m))
                    (e (+ (car m) (cdr m))))
                (loop e
                      (cons `(mark ,(substring text p e))
                            (cons (substring text i p) acc))))))))

    ;; ============================================================
    ;; DB
    ;; ============================================================

    (define entry-columns
      (string-append "to_char(day, 'YYYY-MM-DD') AS day, "
                     "to_char(day, 'Dy DD.MM.YYYY') AS label, body, "
                     "to_char(updated_at, 'YYYY-MM-DD HH24:MI') AS updated "))

    (define (query cfg sql . params)
      (with-db cfg
        (lambda (c) (pg-result->alist-list (apply pg-query c sql params)))))

    (define (today-and-time cfg)
      ;; The day and time at the database (like the tracker's "today").
      (let
          ((r (car (query cfg
                          (string-append
                           "SELECT current_date::text AS today, "
                           "to_char(now(), 'HH24:MI') AS now")))))
        (values (row-field r "today") (row-field r "now"))))

    (define (db-today cfg)
      (row-field (car (query cfg "SELECT current_date::text AS d")) "d"))

    (define (db-time cfg)
      (row-field (car (query cfg "SELECT to_char(now(), 'HH24:MI') AS t"))
                 "t"))

    (define (entry-by-day cfg day)
      (let
          ((rows (query cfg
                        (string-append "SELECT " entry-columns
                                       "FROM diary_entries WHERE day = $1::date")
                        day)))
        (and (pair? rows) (car rows))))

    (define (day-label cfg day)
      (row-field (car (query cfg
                             "SELECT to_char($1::date, 'Dy DD.MM.YYYY') AS l"
                             day))
                 "l"))

    (define (neighbour-days cfg day)
      ;; -> (values previous-day next-day), each an alist row or #f
      (let ((prev (query cfg
                         (string-append
                          "SELECT to_char(day, 'YYYY-MM-DD') AS day, "
                          "to_char(day, 'DD.MM.YYYY') AS label "
                          "FROM diary_entries WHERE day < $1::date "
                          "ORDER BY day DESC LIMIT 1")
                         day))
            (next (query cfg
                         (string-append
                          "SELECT to_char(day, 'YYYY-MM-DD') AS day, "
                          "to_char(day, 'DD.MM.YYYY') AS label "
                          "FROM diary_entries WHERE day > $1::date "
                          "ORDER BY day LIMIT 1")
                         day)))
        (values (and (pair? prev) (car prev)) (and (pair? next) (car next)))))

    (define (save-entry! cfg day body)
      ;; An empty body removes the day.
      (let ((body (trim-blank-lines body)))
        (with-db cfg
          (lambda (c)
            (if (string=? body "")
                (pg-exec c "DELETE FROM diary_entries WHERE day = $1::date"
                         day)
                (pg-exec c
                         (string-append
                          "INSERT INTO diary_entries (day, body) "
                          "VALUES ($1::date, $2) ON CONFLICT (day) DO UPDATE "
                          "SET body = EXCLUDED.body "
                          "WHERE diary_entries.body <> EXCLUDED.body")
                         day
                         body))))))

    (define (append-now! cfg text)
      ;; Adds text to today's entry under the current time.
      (let-values (((today now) (today-and-time cfg)))
        (let ((e (entry-by-day cfg today)))
          (save-entry! cfg today
                       (string-append (stamp-text
                                       (if e (row-field e "body") "")
                                       now)
                                      (trim-blank-lines text)))
          today)))

    (define (delete-entry! cfg day)
      (with-db cfg
        (lambda (c)
          (pg-exec c "DELETE FROM diary_entries WHERE day = $1::date" day))))

    (define (month-index cfg)
      ;; -> rows (ym "YYYY-MM", y, mon "Jan", n), newest first
      (query cfg
             (string-append "SELECT to_char(day, 'YYYY-MM') AS ym, "
                            "to_char(day, 'YYYY') AS y, to_char(day, 'Mon') AS mon, "
                            "count(*)::text AS n FROM diary_entries "
                            "GROUP BY 1, 2, 3 ORDER BY 1 DESC")))

    (define (entries-in-month cfg ym)
      (query cfg
             (string-append "SELECT " entry-columns "FROM diary_entries "
                            "WHERE to_char(day, 'YYYY-MM') = $1 ORDER BY day DESC")
             ym))

    (define (like-escape s)
      (string-fold (lambda (c acc)
                     (string-append acc
                                    (if (memv c '(#\\ #\% #\_))
                                        (string #\\ c)
                                        (string c))))
                   ""
                   s))

    (define (search-entries cfg terms)
      ;; Days whose text contains every term (case-insensitively), or
      ;; whose date (DD.MM.YYYY) does: "12.2026" finds a month.
      (apply query cfg
             (string-append "SELECT " entry-columns
                            "FROM diary_entries WHERE "
                            (string-join
                             (map (lambda (i)
                                    (string-append
                                     "(to_char(day, 'DD.MM.YYYY') || ' ' || body)"
                                     " ILIKE $"
                                     (number->string i)))
                                  (iota (length terms) 1))
                             " AND ")
                            " ORDER BY day DESC LIMIT 300")
             (map (lambda (t) (string-append "%" (like-escape t) "%"))
                  terms)))

    (define (all-entries cfg year)
      ;; -> list of (iso-day . body), sorted; year #f for all
      (map (lambda (r) (cons (row-field r "day") (row-field r "body")))
           (if year
               (query cfg
                      (string-append
                       "SELECT to_char(day, 'YYYY-MM-DD') AS day, body "
                       "FROM diary_entries "
                       "WHERE to_char(day, 'YYYY') = $1 ORDER BY day")
                      year)
               (query cfg
                      (string-append
                       "SELECT to_char(day, 'YYYY-MM-DD') AS day, body "
                       "FROM diary_entries ORDER BY day")))))

    (define (existing-days cfg days)
      ;; the ones of days (ISO strings) that already have an entry
      (if (null? days)
          '()
          (map (lambda (r) (row-field r "day"))
               (query cfg
                      (string-append
                       "SELECT to_char(day, 'YYYY-MM-DD') AS day "
                       "FROM diary_entries "
                       "WHERE day = ANY (string_to_array($1, ',')::date[]) "
                       "ORDER BY day")
                      (string-join days ",")))))

    (define (import-entries! cfg entries mode)
      ;; mode: "skip" keeps existing days, "replace" overwrites them,
      ;; "append" adds the imported text after theirs. One transaction.
      ;; -> alist of counts: added, replaced, appended, skipped
      (let ((added 0) (replaced 0) (appended 0) (skipped 0))
        (with-db cfg
          (lambda (c)
            (with-pg-transaction c
              (lambda (c)
                (for-each (lambda (e)
                            (let* ((rows
                                    (pg-result->alist-list
                                     (pg-query
                                      c
                                      (string-append
                                       "SELECT body FROM diary_entries "
                                       "WHERE day = $1::date")
                                      (car e))))
                                   (old
                                    (and (pair? rows)
                                         (row-field (car rows) "body"))))
                              (cond ((not old)
                                     (pg-exec
                                      c
                                      (string-append
                                       "INSERT INTO diary_entries (day, body) "
                                       "VALUES ($1::date, $2)")
                                      (car e)
                                      (cdr e))
                                     (set! added (+ added 1)))
                                    ((string=? mode "replace")
                                     (pg-exec
                                      c
                                      (string-append
                                       "UPDATE diary_entries SET body = $2 "
                                       "WHERE day = $1::date AND body <> $2")
                                      (car e)
                                      (cdr e))
                                     (set! replaced (+ replaced 1)))
                                    ((string=? mode "append")
                                     (pg-exec
                                      c
                                      (string-append
                                       "UPDATE diary_entries SET body = $2 "
                                       "WHERE day = $1::date")
                                      (car e)
                                      (join-texts old (cdr e)))
                                     (set! appended (+ appended 1)))
                                    (else (set! skipped (+ skipped 1))))))
                          entries)))))
        `((added . ,added)
          (replaced . ,replaced)
          (appended . ,appended)
          (skipped . ,skipped))))

    ;; ============================================================
    ;; Views
    ;; ============================================================

    (define (redirect to)
      (make-http-response 302 (list (cons "Location" to)) ""))

    (define (page req auth title body . opt)
      (html-response (render-page req auth
                                  `((title . ,title)
                                    (active . diary)
                                    ,@(if (pair? opt)
                                          `((body-class . ,(car opt)))
                                          '()))
                                  (html->string body))))

    (define (day-href day . suffix)
      (apply string-append "/diary/" day suffix))

    (define (entry-row-sxml row terms)
      `(li (a (@ (href ,(day-href (row-field row "day"))))
              (span (@ (class "name")) ,(row-field row "label"))
              (span (@ (class "preview"))
                    ,@(highlight (diary-snippet (row-field row "body")
                                                terms
                                                200)
                                 terms)))))

    (define (months-sxml months current)
      ;; one line per year: "2026  Jan 3 · Feb 5 · ..."
      (let loop ((ms months) (year #f) (cur '()) (acc '()))
        (define (flush)
          (if year
              (cons `(li (span (@ (class "year")) ,year)
                         ,@(reverse cur)
                         " "
                         (a (@ (class "export")
                               (href ,(string-append "/diary/export?year="
                                                     year))
                               (title ,(string-append "Download " year
                                                      " as a text file")))
                            "export"))
                    acc)
              acc))
        (cond ((null? ms)
               `(ul (@ (class "diary-months")) ,@(reverse (flush))))
              ((equal? (row-field (car ms) "y") year)
               (loop (cdr ms)
                     year
                     (cons (month-link (car ms) current) cur)
                     acc))
              (else (loop (cdr ms)
                          (row-field (car ms) "y")
                          (list (month-link (car ms) current))
                          (flush))))))

    (define (month-link row current)
      (let ((ym (row-field row "ym")))
        `(a (@ (href ,(string-append "/diary?month=" ym))
               (class ,(and (equal? ym current) "active")))
            ,(row-field row "mon")
            (span (@ (class "n")) ,(row-field row "n")))))

    (define (render-index req auth cfg q month msg)
      (let ((today (db-today cfg)))
        (let* ((terms (search-terms q))
               (months (month-index cfg))
               (month-row (or (and month
                                   (let loop ((ms months))
                                     (cond
                                      ((null? ms) #f)
                                      ((equal? (row-field (car ms) "ym")
                                               month)
                                       (car ms))
                                      (else (loop (cdr ms))))))
                              (and (pair? months) (car months))))
               (month (and month-row (row-field month-row "ym")))
               (rows (cond ((pair? terms) (search-entries cfg terms))
                           (month (entries-in-month cfg month))
                           (else '())))
               (body `((header (@ (class "list-head diary-head"))
                               (form (@ (method "get")
                                        (action "/diary")
                                        (class "search"))
                                     (input
                                      (@ (type "search")
                                         (name "q")
                                         (placeholder "search")
                                         (value ,(or q ""))))
                                     (button (@ (type "submit")) "Search"))
                               (form (@ (method "get")
                                        (action "/diary/go")
                                        (class "search"))
                                     (input
                                      (@ (type "date")
                                         (name "day")
                                         (aria-label "Go to day")
                                         (value ,today)))
                                     (button (@ (type "submit")) "Go"))
                               (a (@ (class "btn") (href "/diary/today"))
                                  "Write today"))
                       ,@(if msg `((p (@ (class "hint")) ,msg)) '())
                       (form (@ (method "post")
                                (action "/diary/add")
                                (class "diary-add"))
                             (textarea (@
                                        (name "text")
                                        (rows "3")
                                        (required #t)
                                        (aria-label "Add to today")
                                        (placeholder
                                         ,(string-append
                                           "A thought for today (" today
                                           "), added under the current"
                                           " time"))))
                             (button (@ (type "submit")) "Add"))
                       ,@(if (pair? months)
                             `((section
                                (@ (class "diary-browse"))
                                ,(months-sxml months
                                              (and (null? terms) month))))
                             '())
                       ,(cond ((pair? terms)
                               `(h2 (@ (class "diary-sub"))
                                    ,(number->string (length rows))
                                    ,(if (= (length rows) 1) " day" " days")
                                    " matching “"
                                    ,q
                                    "” "
                                    (a (@ (href "/diary")) "clear")))
                              (month-row
                               `(h2 (@ (class "diary-sub"))
                                    ,(row-field month-row "mon")
                                    " "
                                    ,(row-field month-row "y")
                                    (span
                                     (@ (class "count"))
                                     ,(row-field month-row "n")
                                     ,(if
                                       (equal? (row-field month-row "n") "1")
                                       " day"
                                       " days"))))
                              (else ""))
                       ,(cond ((pair? rows)
                               `(ul (@ (class "notes diary-list"))
                                    ,@(map
                                       (lambda (r) (entry-row-sxml r terms))
                                       rows)))
                              ((pair? terms)
                               `(p (@ (class "empty")) "Nothing found."))
                              (else `(p
                                      (@ (class "empty"))
                                      "No entries yet. Write one, or "
                                      (a (@ (href "/diary/import")) "import")
                                      " a text file.")))
                       (p (@ (class "diary-io"))
                          (a (@ (href "/diary/import")) "Import")
                          " · "
                          (a (@ (href "/diary/export")) "Export all")
                          " as a text file"))))
          (page req auth "Diary" body))))

    (define (day-nav-sxml cfg day)
      (let-values (((prev next) (neighbour-days cfg day)))
        `(nav (@ (class "diary-nav"))
              ,(if prev
                   `(a (@ (href ,(day-href (row-field prev "day")))
                          (rel "prev"))
                       "← "
                       ,(row-field prev "label"))
                   `(span))
              (a (@ (href "/diary")) "all days")
              ,(if next
                   `(a (@ (href ,(day-href (row-field next "day")))
                          (rel "next"))
                       ,(row-field next "label")
                       " →")
                   `(span)))))

    (define (render-day req auth cfg day)
      (let ((e (entry-by-day cfg day)))
        (page req auth
              (if e (row-field e "label") (day-label cfg day))
              `((header (@ (class "note-head"))
                        (h1 ,(if e (row-field e "label") (day-label cfg day)))
                        ,@(if e
                              `((div (@ (class "meta"))
                                     "updated "
                                     ,(row-field e "updated")))
                              '())
                        (div (@ (class "actions"))
                             (a (@ (class "btn")
                                   (href ,(day-href day "/edit")))
                                ,(if e "Edit" "Write"))
                             ,@(if e
                                   `((form
                                      (@
                                       (method "post")
                                       (action ,(day-href day "/delete"))
                                       (class "inline")
                                       (data-confirm
                                        "Delete this day's entry?"))
                                      (button (@ (class "linkish danger"))
                                              "delete")))
                                   '())))
                ,(day-nav-sxml cfg day)
                ,(if e
                     `(pre (@ (class "note-body diary-body"))
                           ,(row-field e "body"))
                     `(p (@ (class "empty"))
                         "Nothing written on this day."))))))

    (define (render-edit req auth cfg day stamp?)
      (let ((now (db-time cfg)))
        (let* ((e (entry-by-day cfg day))
               (text (if e (row-field e "body") ""))
               (text (if stamp? (stamp-text text now) text))
               (label (if e (row-field e "label") (day-label cfg day)))
               (cancel (if e (day-href day) "/diary")))
          (page req auth
                (string-append "Edit " label)
                `((form (@ (method "post")
                           (action ,(day-href day "/edit"))
                           (class "note-edit editor-form")
                           (data-editor-saved ,(day-href day)))
                        (div (@ (class "editor-bar"))
                             (h1 ,label)
                             (span (@ (class "spacer")))
                             ,(keymap-select-sxml)
                             (button (@ (type "submit")) "Save")
                             (a (@ (href ,cancel) (data-editor-cancel #t))
                                "Cancel"))
                        (textarea (@ (name "body")
                                     (aria-label "Entry")
                                     (data-editor #t)
                                     ;; a stamped entry is continued at its end
                                     (data-caret-end ,(and stamp? #t))
                                     (autofocus #t))
                                  ,text)
                        (div (@ (class "editor-status"))
                             (span (@ (class "mode") (data-editor-mode #t)))
                             (span (@ (class "hint"))
                                   "Saving an empty entry removes"
                                   " the day."))))
                "editor full-editor"))))

    ;; ---- import / export ----

    (define (render-import-form req auth err)
      (page req auth "Import diary"
            `((header (@ (class "feeds-head"))
                      (h1 "Import")
                      (a (@ (href "/diary")) "← back"))
              ,@(if err `((p (@ (class "error")) ,err)) '())
              (p "A text file with one entry per day, as "
                 (a (@ (href "/diary/export")) "export")
                 " writes it: a date line ("
                 (code "01.12.2026")
                 "), a blank"
                 " line, the text, a blank line, the next date. Dates may also"
                 " be written "
                 (code "1.12.2026")
                 ", "
                 (code "2026-12-01")
                 " or without a year ("
                 (code "1.12.")
                 "): those take the year"
                 " of the date before them, or the default year below. Nothing"
                 " is stored until you have seen the preview.")
              (form (@ (method "post")
                       (action "/diary/import")
                       (enctype "multipart/form-data")
                       (class "feed-new diary-import"))
                    (label "Text file (UTF-8) "
                           (input (@ (type "file")
                                     (name "file")
                                     (accept ".txt,text/plain")
                                     (required #t))))
                    (label "Default year (optional) "
                           (input (@ (type "number")
                                     (name "year")
                                     (min "1900")
                                     (max "2999")
                                     (placeholder
                                      "for dates without a year"))))
                    (label "Day for text before the first date (optional) "
                           (input (@ (type "date") (name "preamble"))))
                    (button (@ (type "submit")) "Preview")))))

    (define (render-import-preview req auth cfg filename parsed)
      (let* ((entries (cdr (assq 'entries parsed)))
             (errors (cdr (assq 'errors parsed)))
             (notes (cdr (assq 'notes parsed)))
             (existing (if (null? errors)
                           (existing-days cfg (map car entries))
                           '()))
             (dotted (lambda (iso) (ymd->dotted (iso->ymd iso)))))
        (page req auth "Import diary"
              `((header (@ (class "feeds-head"))
                        (h1 "Import preview")
                        (a (@ (href "/diary/import"))
                           "← choose another file"))
                (p (strong ,filename)
                   ": "
                   ,(number->string (length entries))
                   ,(if (= (length entries) 1) " day" " days")
                   ,@(if (pair? entries)
                         `(", "
                           ,(dotted (caar entries))
                           " to "
                           ,(dotted (car
                                     (list-ref entries
                                               (- (length entries) 1))))
                           ".")
                         '(".")))
                ,@(if (pair? errors)
                      `((p (@ (class "error"))
                           "The file cannot be imported as it is:")
                        (ul (@ (class "diary-problems"))
                            ,@(map (lambda (m) `(li ,m)) errors))
                        (p "Fix the file, or give a default year or a day for"
                           " the leading text, and "
                           (a (@ (href "/diary/import")) "try again")
                           "."))
                      '())
                ,@(if (pair? notes)
                      `((ul (@ (class "diary-notes"))
                            ,@(map (lambda (m) `(li ,m)) notes)))
                      '())
                ,@(if (and (null? errors) (pair? entries))
                      `(,@(if (pair? existing)
                              `((p ,(number->string (length existing))
                                   ,(if (= (length existing) 1)
                                        " day already has"
                                        " days already have")
                                   " an entry: "
                                   ,(string-join
                                     (map
                                      dotted
                                      (if (> (length existing) 12)
                                          (list-head existing 12)
                                          existing))
                                     ", ")
                                   ,(if
                                     (> (length existing) 12)
                                     (string-append
                                      " and "
                                      (number->string
                                       (- (length existing) 12))
                                      " more")
                                     "")))
                              '())
                        (form (@ (method "post")
                                 (action "/diary/import/apply")
                                 (class "diary-import"))
                              ;; the regularized text: the apply step parses
                              ;; it again, so nothing hinges on the upload
                              (textarea (@ (name "text") (hidden #t))
                                        ,(format-diary-text entries))
                              ,@(if (pair? existing)
                                    `((fieldset
                                       (legend
                                        "Days that already have an entry")
                                       (label
                                        (input
                                         (@ (type "radio")
                                            (name "mode")
                                            (value "skip")
                                            (checked #t)))
                                        " keep them, skip the imported text")
                                       (label
                                        (input
                                         (@ (type "radio")
                                            (name "mode")
                                            (value "append")))
                                        " add the imported text after theirs")
                                       (label
                                        (input
                                         (@ (type "radio")
                                            (name "mode")
                                            (value "replace")))
                                        " replace them with the"
                                        " imported text")))
                                    `((input
                                       (@ (type "hidden")
                                          (name "mode")
                                          (value "skip")))))
                              (div (@ (class "actions"))
                                   (button
                                    (@ (type "submit"))
                                    "Import "
                                    ,(number->string (length entries))
                                    ,(if (= (length entries) 1)
                                         " day"
                                         " days"))
                                   (a (@ (href "/diary")) "Cancel"))))
                      '())))))

    (define (list-head l k)
      (if (or (= k 0) (null? l))
          '()
          (cons (car l) (list-head (cdr l) (- k 1)))))

    (define max-import-bytes (* 4 1024 1024))

    (define (find-part parts name)
      (let loop ((ps parts))
        (cond ((null? ps) #f)
              ((equal? (part-ref (car ps) 'name) name) (car ps))
              (else (loop (cdr ps))))))

    (define (part-string part)
      ;; UTF-8 text of a part, or #f when it is not valid UTF-8
      (guard (e (else #f)) (utf8->string (part-ref part 'body))))

    (define (handle-import-upload req auth cfg)
      (let* ((boundary (multipart-boundary
                        (http-request-header req "Content-Type")))
             (bv (or (http-request-body-bytes req) (bytevector))))
        (cond ((not boundary)
               (render-import-form req auth "Expected a file upload."))
              ((> (bytevector-length bv) max-import-bytes)
               (render-import-form req auth
                                   "The file is too large (limit 4 MB)."))
              (else (let* ((parts (parse-multipart-bytes bv boundary))
                           (file (find-part parts "file"))
                           (text (and file (part-string file)))
                           (field (lambda (name)
                                    (let ((p (find-part parts name)))
                                      (string-trim-both
                                       (or (and p (part-string p)) "")))))
                           (year (string->number (field "year")))
                           (preamble (field "preamble")))
                      (cond ((not file)
                             (render-import-form req auth "No file chosen."))
                            ((not text)
                             (render-import-form req auth
                                                 "The file is not UTF-8 text."))
                            (else (render-import-preview
                                   req
                                   auth
                                   cfg
                                   (let ((n (part-ref file 'filename)))
                                     (if (non-empty-string? n) n "the file"))
                                   (parse-diary-text
                                    text
                                    (and (exact-integer? year)
                                         (<= 1 year 9999)
                                         year)
                                    (and (valid-iso-date? preamble)
                                         preamble))))))))))

    (define (handle-import-apply req auth cfg)
      (let* ((form (http-request-form req))
             (parsed (parse-diary-text (form-ref form "text" "")))
             (mode (form-ref form "mode" "skip"))
             (mode (if (member mode '("skip" "append" "replace"))
                       mode
                       "skip")))
        (if (pair? (cdr (assq 'errors parsed)))
            (render-import-form req auth "The import text was not valid.")
            (let* ((counts (import-entries! cfg
                                            (cdr (assq 'entries parsed))
                                            mode))
                   (n (lambda (k) (cdr (assq k counts))))
                   (part (lambda (k word)
                           (if (> (n k) 0)
                               (list (string-append (number->string (n k))
                                                    " "
                                                    word))
                               '()))))
              (render-index req auth cfg #f #f
                            (string-append
                             "Imported: "
                             (let
                                 ((ps (append (part 'added "new")
                                              (part 'appended "appended")
                                              (part 'replaced "replaced")
                                              (part 'skipped "skipped"))))
                               (if (null? ps)
                                   "nothing"
                                   (string-join ps ", ")))
                             "."))))))

    (define (handle-export cfg year)
      (let
          ((year (and year
                      (= (string-length year) 4)
                      (all-digits? year)
                      year)))
        (make-http-response 200
                            (list (cons "Content-Type"
                                        "text/plain; charset=utf-8")
                                  (cons
                                   "Content-Disposition"
                                   (string-append
                                    "attachment; filename=\"diary"
                                    (if year (string-append "-" year) "")
                                    ".txt\"")))
                            (format-diary-text (all-entries cfg year)))))

    ;; ============================================================
    ;; Routes
    ;; ============================================================

    (define (query-param req name)
      (let ((p (assoc name (url-query-params (http-request-url req)))))
        (and p (string? (cdr p)) (cdr p))))

    (define (with-day params proc)
      ;; proc gets the day from the URL when it is a valid ISO date
      (let ((day (params-ref params "day")))
        (if (valid-iso-date? day)
            (proc day)
            (render-error 404 "No such day."))))

    (define (install-diary-routes! router cfg auth)
      (define (authed handler) (require-auth auth handler))

      (router-add! router "GET" "/diary"
        (authed (lambda (req params)
                  (render-index req auth cfg
                                (query-param req "q")
                                (query-param req "month")
                                #f))))

      (router-add! router "POST" "/diary/add"
        (authed (lambda (req params)
                  (let ((text (form-ref (http-request-form req) "text" "")))
                    (if (non-empty-trimmed? text)
                        (redirect (day-href (append-now! cfg text)))
                        (redirect "/diary"))))))

      (router-add! router "GET" "/diary/today"
        (authed (lambda (req params)
                  (redirect (day-href (db-today cfg) "/edit?stamp=1")))))

      (router-add! router "GET" "/diary/go"
        (authed (lambda (req params)
                  (let ((day (query-param req "day")))
                    (redirect (if (valid-iso-date? day)
                                  (day-href day)
                                  "/diary"))))))

      (router-add! router "GET" "/diary/export"
        (authed (lambda (req params)
                  (handle-export cfg (query-param req "year")))))

      (router-add! router "GET" "/diary/import"
        (authed (lambda (req params) (render-import-form req auth #f))))

      (router-add! router "POST" "/diary/import"
        (authed (lambda (req params) (handle-import-upload req auth cfg))))

      (router-add! router "POST" "/diary/import/apply"
        (authed (lambda (req params) (handle-import-apply req auth cfg))))

      (router-add! router "GET" "/diary/:day"
        (authed (lambda (req params)
                  (with-day params
                    (lambda (day) (render-day req auth cfg day))))))

      (router-add! router "GET" "/diary/:day/edit"
        (authed (lambda (req params)
                  (with-day params
                    (lambda (day)
                      (render-edit req auth cfg day
                                   (equal? (query-param req "stamp")
                                           "1")))))))

      (router-add! router "POST" "/diary/:day/edit"
        (authed (lambda (req params)
                  (with-day params
                    (lambda (day)
                      (save-entry! cfg day
                                   (strip-dangling-stamp
                                    (form-ref (http-request-form req)
                                              "body"
                                              "")))
                      (redirect (day-href day)))))))

      (router-add! router "POST" "/diary/:day/delete"
        (authed (lambda (req params)
                  (with-day params
                    (lambda (day)
                      (delete-entry! cfg day)
                      (redirect "/diary")))))))))
