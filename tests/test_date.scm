;; Unit tests for (dabsite date).

(import (scheme base)
        (scm module))
(module-search-path! (cons "src" (module-search-path)))

(import (scm test)
        (dabsite date))

(test-runner-factory scm-test-runner)
(test-begin "date")

(test-group "months and years"
  (test-equal '(2026 2 28) (date+months '(2026 1 31) 1))
  ;; backwards across the year boundary (January -> December before)
  (test-equal '(2025 12 15) (date+months '(2026 1 15) -1))
  (test-equal '(2025 1 1) (date+months '(2026 1 1) -12))
  (test-equal '(2028 2 28) (date+years '(2027 2 28) 1))
  (test-equal '(2027 2 28) (date+years '(2028 2 29) -1)))

(test-group "days and weekdays"
  (test-equal '(2027 1 1) (date+days '(2026 12 31) 1))
  (test-equal 1 (weekday-of '(2026 12 14)))   ; Monday
  (test-equal 7 (weekday-of '(2026 12 13))))  ; Sunday

(test-group "parse and format"
  (test-equal '(2026 2 28) (parse-iso-date "2026-02-28"))
  (test-eqv #f (parse-iso-date "2026-02-29"))
  (test-eqv #f (parse-iso-date "2026-1x-01"))
  (test-eqv #f (parse-iso-date "26-01-01"))
  (test-equal "2026-03-05" (format-date '(2026 3 5)))
  (test-equal "05.03.2026" (format-dotted '(2026 3 5)))
  (test-assert (valid-date? 2028 2 29))
  (test-assert (not (valid-date? 2027 2 29))))

(test-end "date")
