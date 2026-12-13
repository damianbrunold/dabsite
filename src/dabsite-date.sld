(define-library (dabsite date)
  (import (scheme base)
          (scheme char)
          (srfi 13))
  (export date+days
          date+months
          date+years
          date->jdn
          days-in-month
          format-date
          format-dotted
          jdn->date
          last-day-of-month
          leap-year?
          pad2
          parse-iso-date
          valid-date?
          weekday-of)
  (begin

    ;; ============================================================
    ;; Calendar dates as (year month day) lists, shared by the
    ;; calendar, the church year and the diary. Arithmetic goes through
    ;; Julian Day Numbers (proleptic Gregorian calendar). No time of day
    ;; and no time zones here: the database deals with those.
    ;; ============================================================

    (define (pad2 n)
      (let ((s (number->string n))) (if (< n 10) (string-append "0" s) s)))

    ;; The Julian Day Number of y-m-d.
    (define (date->jdn y m d)
      (let* ((a (quotient (- 14 m) 12))
             (y2 (- (+ y 4800) a))
             (m2 (- (+ m (* 12 a)) 3)))
        (+ d
           (quotient (+ (* 153 m2) 2) 5)
           (* 365 y2)
           (quotient y2 4)
           (- (quotient y2 100))
           (quotient y2 400)
           -32045)))

    ;; The date of a Julian Day Number, as (year month day).
    (define (jdn->date jdn)
      (let* ((a (+ jdn 32044))
             (b (quotient (+ (* 4 a) 3) 146097))
             (c (- a (quotient (* 146097 b) 4)))
             (d (quotient (+ (* 4 c) 3) 1461))
             (e (- c (quotient (* 1461 d) 4)))
             (m (quotient (+ (* 5 e) 2) 153))
             (day (+ 1 (- e (quotient (+ (* 153 m) 2) 5))))
             (month (- (+ m 3) (* 12 (quotient m 10))))
             (year (+ (* 100 b) d -4800 (quotient m 10))))
        (list year month day)))

    (define (date+days date n) (jdn->date (+ (apply date->jdn date) n)))

    ;; ISO weekday: 1 = Monday ... 7 = Sunday.
    (define (weekday-of date)
      (+ 1 (modulo (apply date->jdn date) 7)))

    (define (leap-year? y)
      (and (= 0 (modulo y 4))
           (or (not (= 0 (modulo y 100))) (= 0 (modulo y 400)))))

    (define (days-in-month y m)
      (case m
        ((1 3 5 7 8 10 12) 31)
        ((4 6 9 11) 30)
        (else (if (leap-year? y) 29 28))))

    (define last-day-of-month days-in-month)

    ;; n months later (or earlier), the day clamped to the target month:
    ;; (date+months '(2026 1 31) 1) => (2026 2 28).
    (define (date+months date n)
      (let* ((y (car date))
             (m (cadr date))
             (d (caddr date))
             (total (+ (- m 1) n))
             (ny (+ y (floor-quotient total 12)))
             (nm (+ 1 (modulo total 12))))
        (list ny nm (min d (days-in-month ny nm)))))

    (define (date+years date n)
      (let* ((ny (+ (car date) n))
             (m (cadr date)))
        (list ny m (min (caddr date) (days-in-month ny m)))))

    (define (valid-date? y m d)
      (and (integer? y) (integer? m) (integer? d)
           (<= 1 y 9999) (<= 1 m 12) (<= 1 d (days-in-month y m))))

    ;; "YYYY-MM-DD" -> (y m d), or #f unless it is a valid date.
    (define (parse-iso-date s)
      (define (digits? s)
        (and (> (string-length s) 0) (string-every char-numeric? s)))
      (and (string? s)
           (= (string-length s) 10)
           (char=? (string-ref s 4) #\-)
           (char=? (string-ref s 7) #\-)
           (let ((ys (substring s 0 4))
                 (ms (substring s 5 7))
                 (ds (substring s 8 10)))
             (and (digits? ys) (digits? ms) (digits? ds)
                  (let ((y (string->number ys))
                        (m (string->number ms))
                        (d (string->number ds)))
                    (and (valid-date? y m d) (list y m d)))))))

    ;; "YYYY-MM-DD"
    (define (format-date d)
      (string-append (string-pad (number->string (car d)) 4 #\0)
                     "-"
                     (pad2 (cadr d))
                     "-"
                     (pad2 (caddr d))))

    ;; "DD.MM.YYYY"
    (define (format-dotted d)
      (string-append (pad2 (caddr d))
                     "."
                     (pad2 (cadr d))
                     "."
                     (string-pad (number->string (car d)) 4 #\0)))))
