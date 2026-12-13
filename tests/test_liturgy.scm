;; Unit tests for (dabsite liturgy) — the church year.

(import (scheme base)
        (scheme process-context)
        (scm module))
(module-search-path! (cons "src" (module-search-path)))

(import (srfi 64)
        (scm test)
        (dabsite liturgy))

(test-runner-factory scm-test-runner)
(test-begin "liturgy")

(define (title ymd) (cdr (assq 'title (liturgical-day ymd 0))))
(define (week ymd) (cdr (assq 'label (liturgical-week ymd))))
(define (ps ymd) (psalter-roman ymd))

(test-group "Easter"
  (for-each (lambda (e) (test-equal e (easter-date (car e))))
            '((2019 4 21) (2020 4 12) (2021 4 4) (2022 4 17) (2023 4 9)
              (2024 3 31) (2025 4 20) (2026 4 5) (2027 3 28) (2028 4 16)
              (2029 4 1) (2030 4 21))))

(test-group "Sundays and movable feasts"
  (test-equal "1. Adventssonntag" (title '(2026 11 29)))
  (test-equal "3. Adventssonntag (Gaudete)" (title '(2026 12 13)))
  (test-equal "Christkönigssonntag – Christus, König der Welt"
              (title '(2026 11 22)))
  (test-equal "28. Sonntag im Jahreskreis" (title '(2026 10 11)))
  (test-equal "12. Sonntag im Jahreskreis" (title '(2025 6 22)))
  (test-equal "2. Sonntag im Jahreskreis" (title '(2026 1 18)))
  (test-equal "Taufe des Herrn" (title '(2026 1 11)))
  ;; 6.1. on a Sunday: Baptism the Sunday after
  (test-equal "Erscheinung des Herrn" (title '(2030 1 6)))
  (test-equal "Taufe des Herrn" (title '(2030 1 13)))
  (test-equal "2. Sonntag nach Weihnachten" (title '(2027 1 3)))
  (test-equal "Fest der Heiligen Familie" (title '(2026 12 27)))
  ;; Christmas on a Sunday: Holy Family on 30.12.
  (test-equal "Fest der Heiligen Familie" (title '(2022 12 30)))
  (test-equal "Aschermittwoch" (title '(2026 2 18)))
  (test-equal "1. Fastensonntag" (title '(2026 2 22)))
  (test-equal "4. Fastensonntag (Laetare)" (title '(2026 3 15)))
  (test-equal "Palmsonntag" (title '(2026 3 29)))
  (test-equal "Montag der Karwoche" (title '(2026 3 30)))
  (test-equal "Karfreitag" (title '(2026 4 3)))
  (test-equal "Ostermontag" (title '(2026 4 6)))
  (test-equal "Dienstag der Osteroktav" (title '(2026 4 7)))
  (test-equal "2. Sonntag der Osterzeit – Weisser Sonntag" (title '(2026 4 12)))
  (test-equal "Christi Himmelfahrt" (title '(2026 5 14)))
  (test-equal "Pfingstsonntag" (title '(2026 5 24)))
  (test-equal "Pfingstmontag" (title '(2026 5 25)))
  (test-equal "Dreifaltigkeitssonntag" (title '(2026 5 31)))
  (test-equal "Fronleichnam" (title '(2026 6 4)))
  (test-equal "Heiligstes Herz Jesu" (title '(2026 6 12)))
  (test-equal "2. Tag der Weihnachtsoktav" (title '(2026 12 26)))
  (test-eqv #f (title '(2026 10 13))))

(define (day ymd level . epi) (apply liturgical-day ymd level epi))
(define (t* ymd level . epi) (cdr (assq 'title (apply day ymd level epi))))
(define (others ymd level) (map car (cdr (assq 'others (day ymd level)))))

(test-group "saints and precedence (cases from the Swiss Direktorium)"
  ;; Annunciation on Maundy Thursday 2027: Monday after the 2nd Sunday
  ;; of Easter
  (test-equal "Gründonnerstag" (t* '(2027 3 25) 1))
  (test-equal "Verkündigung des Herrn" (t* '(2027 4 5) 1))
  ;; Immaculata on the 2nd Sunday of Advent 2024: Monday
  (test-equal "2. Adventssonntag" (t* '(2024 12 8) 1))
  (test-equal "Hochfest der ohne Erbsünde empfangenen Jungfrau und Gottesmutter Maria"
              (t* '(2024 12 9) 1))
  ;; Hl. Josef on Palm Sunday 2008: the Saturday before
  (test-equal "Hl. Josef, Bräutigam der Gottesmutter Maria" (t* '(2008 3 15) 1))
  ;; a saint's feast on a Sunday in Ordinary Time falls away (Jakobus 2027)
  (test-equal "17. Sonntag im Jahreskreis" (t* '(2027 7 25) 1))
  ;; a feast of the Lord replaces it (Verklärung 2028)
  (test-equal "Verklärung des Herrn" (t* '(2028 8 6) 1))
  ;; the regional calendar moves Matthias, Heimsuchung, Elisabeth
  (test-equal "Hl. Matthias, Apostel" (t* '(2026 2 24) 2))
  (test-eqv #f (t* '(2027 5 14) 2))
  (test-equal "Hl. Matthias, Apostel" (t* '(2027 5 14) 1))
  (test-equal "Mariä Heimsuchung" (t* '(2026 7 2) 2))
  (test-equal "Hl. Elisabeth von Thüringen, Landgräfin" (t* '(2026 11 19) 2))
  ;; Switzerland and Chur
  (test-equal "Hl. Niklaus von Flüe, Einsiedler, Friedensstifter, Landespatron"
              (t* '(2026 9 25) 3))
  (test-equal '("Hl. Niklaus von Flüe, Einsiedler, Friedensstifter")
              (others '(2026 9 25) 2))
  (test-equal "Hl. Luzius, Bischof von Chur, Märtyrer, Hauptpatron des Bistums"
              (t* '(2026 12 2) 3))
  (test-eqv 'H (cdr (assq 'rank (day '(2026 12 2) 3))))
  ;; Pfingstmontag: only Maria, Mutter der Kirche beside it (Beda, Gregor
  ;; VII. and Maria Magdalena von Pazzi fall away)
  (test-equal "Pfingstmontag" (t* '(2026 5 25) 1))
  (test-equal '("Maria, Mutter der Kirche") (others '(2026 5 25) 1))
  ;; Unbeflecktes Herz Mariä displaces Antonius von Padua (2026)
  (test-equal "Unbeflecktes Herz Mariä" (t* '(2026 6 13) 1))
  (test-equal '() (others '(2026 6 13) 1))
  ;; Lent: Polykarp only commemorated; Holy Week: Turibio falls away
  (test-eqv #f (t* '(2027 2 23) 1))
  (test-equal '("Hl. Polykarp, Bischof von Smyrna, Märtyrer") (others '(2027 2 23) 1))
  (test-equal '() (others '(2027 3 23) 1))
  ;; optional memorials stay options beside the weekday
  (test-eqv #f (t* '(2026 1 21) 2))
  (test-equal 2 (length (others '(2026 1 21) 2)))
  (test-equal "Hl. Antonius, Mönchsvater in Ägypten" (t* '(2026 1 17) 1))
  (test-eqv #f (t* '(2026 1 17) 0)))

(test-group "Epiphany on the Sunday between 2. and 8.1."
  (test-equal "Erscheinung des Herrn" (t* '(2027 1 3) 0 #t))
  (test-eqv #f (t* '(2027 1 6) 0 #t))
  (test-equal "Taufe des Herrn" (t* '(2027 1 10) 0 #t))
  ;; on 7.1.: Taufe des Herrn the Monday after
  (test-equal "Erscheinung des Herrn" (t* '(2029 1 7) 0 #t))
  (test-equal "Taufe des Herrn" (t* '(2029 1 8) 0 #t))
  (test-equal "1. Woche im Jahreskreis"
              (cdr (assq 'label (liturgical-week '(2029 1 9) #t))))
  (test-equal "2. Sonntag im Jahreskreis" (t* '(2029 1 14) 0 #t))
  (test-equal "I" (psalter-roman '(2029 1 9) #t))
  ;; on 6.1. instead (default)
  (test-equal "Erscheinung des Herrn" (t* '(2029 1 6) 0))
  (test-equal "Taufe des Herrn" (t* '(2029 1 7) 0)))

(test-group "weeks"
  (test-equal "27. Woche im Jahreskreis" (week '(2026 10 10)))
  (test-equal "28. Woche im Jahreskreis" (week '(2026 10 11)))
  (test-equal "1. Woche im Jahreskreis" (week '(2026 1 12)))
  (test-equal "Woche nach Aschermittwoch" (week '(2026 2 19)))
  (test-equal "Karwoche" (week '(2026 4 1)))
  (test-equal "Osteroktav" (week '(2026 4 8)))
  (test-equal "7. Osterwoche" (week '(2026 5 23)))
  (test-equal "8. Woche im Jahreskreis" (week '(2026 5 26)))
  (test-equal "7. Woche im Jahreskreis" (week '(2027 5 18)))
  (test-equal "34. Woche im Jahreskreis" (week '(2026 11 28)))
  (test-equal "Weihnachtsoktav" (week '(2026 12 25)))
  (test-equal "Weihnachtszeit" (week '(2027 1 2))))

(test-group "psalter"
  (test-equal "I" (ps '(2026 11 29)))
  (test-equal "III" (ps '(2026 12 13)))
  (test-equal "IV" (ps '(2026 12 24)))
  (test-equal "I" (ps '(2026 1 12)))
  (test-equal "IV" (ps '(2026 2 19)))
  (test-equal "I" (ps '(2026 2 22)))
  (test-equal "II" (ps '(2026 3 30)))
  (test-equal "I" (ps '(2026 4 6)))
  (test-equal "II" (ps '(2026 11 22)))
  (test-equal "IV" (ps '(2026 10 11))))

(test-end "liturgy")
