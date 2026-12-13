(define-library (dabsite liturgy)
  (import (scheme base)
          (only (srfi 1) filter)
          (dabsite liturgy-data))
  (export easter-date
          liturgical-day
          liturgical-week
          psalter-roman
          sanctorale-levels)
  (begin

    ;; ============================================================
    ;; The Roman Catholic church year, as used in the German-speaking
    ;; area: seasons and weeks, the names of the Sundays and the movable
    ;; feasts, the week of the four-week psalter (Psalterwoche), and the
    ;; saints of the day from the general calendar plus, optionally, the
    ;; regional calendar of the German-speaking area and the proper
    ;; calendars of Switzerland and the diocese of Chur (data in
    ;; (dabsite liturgy-data)).
    ;;
    ;; Dates are (year month day) lists; internally Julian Day Numbers.
    ;; Epiphany, Ascension and Corpus Christi stay on their own days, as
    ;; in Germany, Austria and Switzerland.
    ;; ============================================================

    ;; ---- date arithmetic ----

    (define (jdn y m d)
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

    (define (jdn->ymd j)
      (let* ((a (+ j 32044))
             (b (quotient (+ (* 4 a) 3) 146097))
             (c (- a (quotient (* 146097 b) 4)))
             (d (quotient (+ (* 4 c) 3) 1461))
             (e (- c (quotient (* 1461 d) 4)))
             (m (quotient (+ (* 5 e) 2) 153)))
        (list (+ (* 100 b) d -4800 (quotient m 10))
              (+ m 3 (* -12 (quotient m 10)))
              (+ e (- (quotient (+ (* 153 m) 2) 5)) 1))))

    ;; 0 = Monday ... 6 = Sunday
    (define (wd j) (modulo j 7))
    (define (sunday? j) (= (wd j) 6))

    (define (sunday-on-or-before j) (- j (modulo (+ (wd j) 1) 7)))
    (define (sunday-after j) (+ (sunday-on-or-before j) 7))

    (define (easter-jdn y)
      ;; anonymous Gregorian algorithm (Meeus/Jones/Butcher)
      (let* ((a (modulo y 19))
             (b (quotient y 100))
             (c (modulo y 100))
             (d (quotient b 4))
             (e (modulo b 4))
             (f (quotient (+ b 8) 25))
             (g (quotient (+ (- b f) 1) 3))
             (h (modulo (+ (* 19 a) b (- d) (- g) 15) 30))
             (i (quotient c 4))
             (k (modulo c 4))
             (l (modulo (+ 32 (* 2 e) (* 2 i) (- h) (- k)) 7))
             (m (quotient (+ a (* 11 h) (* 22 l)) 451))
             (n (+ h l (* -7 m) 114)))
        (jdn y (quotient n 31) (+ (modulo n 31) 1))))

    (define (easter-date y)
      "Easter Sunday of year y as (year month day)."
      (jdn->ymd (easter-jdn y)))

    ;; ---- the fixed points of a civil year ----

    (define (advent1 y)
      ;; the fourth Sunday of Advent is the last Sunday before 25.12.
      (- (sunday-on-or-before (- (jdn y 12 25) 1)) 21))

    ;; Epiphany on 6.1. (#f) or, where 6.1. is not a public holiday, on
    ;; the Sunday between 2. and 8.1. (#t); per call, see liturgical-day
    (define epiphany-on-sunday (make-parameter #f))

    (define (epiphany y)
      (if (epiphany-on-sunday) (sunday-on-or-before (jdn y 1 8)) (jdn y 1 6)))

    (define (baptism y)
      ;; Taufe des Herrn: the Sunday after Epiphany; when Epiphany is
      ;; kept on Sunday 7. or 8.1., the Monday after it
      (let ((e (epiphany y)))
        (if (and (epiphany-on-sunday) (>= e (jdn y 1 7)))
            (+ e 1)
            (sunday-after e))))

    (define (holy-family y)
      ;; the Sunday within the octave of Christmas, else 30.12.
      (let ((s (sunday-after (jdn y 12 25))))
        (if (<= s (jdn y 12 31)) s (jdn y 12 30))))

    ;; ---- seasons and weeks ----
    ;;
    ;; (season . week): advent 1-4; christmas (week counted from the
    ;; Sunday after Christmas, 0 before it); ordinary 1-34; lent 0 (Ash
    ;; Wednesday to Saturday) and 1-6 (6 = Holy Week); easter 1-8
    ;; (1 = octave, 8 = Pentecost Sunday). Weeks begin on Sunday.

    (define (season-week j)
      (let* ((y (car (jdn->ymd j)))
             (e (easter-jdn y))
             (ash (- e 46))
             (pent (+ e 49))
             (a1 (advent1 y))
             (xmas (jdn y 12 25)))
        (cond ((>= j xmas)
               (cons 'christmas (christmas-week j (sunday-after xmas))))
              ((>= j a1) (cons 'advent (+ 1 (quotient (- j a1) 7))))
              ((<= j (baptism y))
               (cons 'christmas
                     (christmas-week j (sunday-after (jdn (- y 1) 12 25)))))
              ((< j ash)
               (cons 'ordinary
                     (+ 1
                        (quotient (- j (sunday-on-or-before (baptism y)))
                                  7))))
              ((< j (+ ash 4)) (cons 'lent 0))
              ((< j e) (cons 'lent (+ 1 (quotient (- j (+ ash 4)) 7))))
              ((<= j pent) (cons 'easter (+ 1 (quotient (- j e) 7))))
              (else (cons 'ordinary
                          (- 34
                             (quotient (- (- a1 7) (sunday-on-or-before j))
                                       7)))))))

    (define (christmas-week j first-sunday)
      (if (< j first-sunday) 0 (+ 1 (quotient (- j first-sunday) 7))))

    (define (psalter j)
      ;; 1-4: the cycle starts anew with week I on the first Sunday of
      ;; Advent, in the first week of the year (after the Baptism of
      ;; the Lord), on the first Sunday of Lent and on Easter Sunday;
      ;; the days after Ash Wednesday take week IV, the days of
      ;; Christmas before the first Sunday after it go on with week IV
      ;; of Advent.
      (let* ((sw (season-week j))
             (n (cdr sw)))
        (case (car sw)
          ((lent) (if (= n 0) 4 (+ 1 (modulo (- n 1) 4))))
          ((christmas) (if (= n 0) 4 (+ 1 (modulo (- n 1) 4))))
          (else (+ 1 (modulo (- n 1) 4))))))

    (define (roman n) (vector-ref #("" "I" "II" "III" "IV") n))

    (define (psalter-roman ymd . epi)
      "The Psalterwoche of a day: \"I\" to \"IV\". Optional: #t when
       Epiphany is kept on the Sunday between 2. and 8.1."
      (parameterize ((epiphany-on-sunday (and (pair? epi) (car epi))))
        (roman (psalter (apply jdn ymd)))))

    (define (week-label j)
      (let* ((sw (season-week j))
             (n (cdr sw))
             (num (lambda (k) (string-append (number->string k) ". "))))
        (case (car sw)
          ((advent) (string-append (num n) "Adventswoche"))
          ((christmas)
           (let ((ymd (jdn->ymd j)))
             (if (or (= (cadr ymd) 12) (equal? (cdr ymd) '(1 1)))
                 "Weihnachtsoktav"
                 "Weihnachtszeit")))
          ((ordinary) (string-append (num n) "Woche im Jahreskreis"))
          ((lent)
           (cond ((= n 0) "Woche nach Aschermittwoch")
                 ((= n 6) "Karwoche")
                 (else (string-append (num n) "Fastenwoche"))))
          ((easter)
           (cond ((= n 1) "Osteroktav")
                 ((= n 8) "Pfingsten")
                 (else (string-append (num n) "Osterwoche"))))
          (else ""))))

    (define (week-label-short j)
      ;; for narrow places: "28. Wo. i. Jk.", "3. Adventswo.", ...
      (let* ((sw (season-week j))
             (n (cdr sw))
             (num (lambda (k) (string-append (number->string k) ". "))))
        (case (car sw)
          ((advent) (string-append (num n) "Adventswo."))
          ((christmas)
           (if (string=? (week-label j) "Weihnachtsoktav")
               "Weihn.-Oktav"
               "Weihn.-Zeit"))
          ((ordinary) (string-append (num n) "Wo. i. Jk."))
          ((lent)
           (cond ((= n 0) "n. Aschermittwoch")
                 ((= n 6) "Karwoche")
                 (else (string-append (num n) "Fastenwo."))))
          ((easter)
           (cond ((= n 1) "Osteroktav")
                 ((= n 8) "Pfingsten")
                 (else (string-append (num n) "Osterwo."))))
          (else ""))))

    (define (liturgical-week ymd . epi)
      (parameterize ((epiphany-on-sunday (and (pair? epi) (car epi))))
        (liturgical-week* ymd)))

    (define (liturgical-week* ymd)
      "The liturgical week of a day: an alist with season (symbol),
       week (number), label (\"3. Adventswoche\", \"28. Woche im
       Jahreskreis\", ...), short (an abbreviated label) and psalter
       (\"I\" to \"IV\")."
      (let* ((j (apply jdn ymd))
             (sw (season-week j)))
        `((season . ,(car sw))
          (week . ,(cdr sw))
          (label . ,(week-label j))
          (short . ,(week-label-short j))
          (psalter . ,(roman (psalter j))))))

    ;; ---- the temporale: Sundays, movable feasts, privileged days ----
    ;;
    ;; A celebration is (name rank precedence): rank one of H (Hochfest),
    ;; F (Fest), G (gebotener Gedenktag), g (nichtgebotener Gedenktag),
    ;; S (Sonntag), T (privileged day without a rank: Aschermittwoch,
    ;; Kar- and Ostertage), W (weekday). Precedence follows the table
    ;; of liturgical days (1 highest ... 13 ordinary weekday).

    (define (c name rank prec . id)
      (list name rank prec (and (pair? id) (car id))))
    (define (c-name c) (car c))
    (define (c-rank c) (cadr c))
    (define (c-prec c) (caddr c))
    (define (c-id c) (cadddr c))

    (define weekday-names
      #("Montag" "Dienstag" "Mittwoch" "Donnerstag" "Freitag" "Samstag"
        "Sonntag"))

    (define (nth k) (string-append (number->string k) ". "))

    (define (temporale j)
      ;; the celebration of the day from the church year itself
      (let* ((ymd (jdn->ymd j))
             (y (car ymd))
             (e (easter-jdn y))
             (sw (season-week j))
             (season (car sw))
             (n (cdr sw))
             (md (list (cadr ymd) (caddr ymd))))
        (cond
         ;; Christmas time
         ((equal? md '(12 25))
          (c "Hochfest der Geburt des Herrn – Weihnachten" 'H 2))
         ((= j (holy-family y)) (c "Fest der Heiligen Familie" 'F 5))
         ((equal? md '(1 1))
          (c "Hochfest der Gottesmutter Maria – Neujahr" 'H 3))
         ((= j (epiphany y)) (c "Erscheinung des Herrn" 'H 2))
         ((= j (baptism y)) (c "Taufe des Herrn" 'F 5))
         ((and (eq? season 'christmas) (sunday? j) (= (cadr ymd) 1))
          (c "2. Sonntag nach Weihnachten" 'S 6))
         ((and (eq? season 'christmas) (>= (caddr ymd) 26) (= (cadr ymd) 12))
          (c (string-append (number->string (- (caddr ymd) 24))
                            ". Tag der Weihnachtsoktav")
             'W
             9))
         ;; Advent
         ((and (eq? season 'advent) (sunday? j))
          (c (string-append (nth n)
                            "Adventssonntag"
                            (if (= n 3) " (Gaudete)" ""))
             'S
             2))
         ((and (eq? season 'advent) (= (cadr ymd) 12) (>= (caddr ymd) 17))
          (c #f 'W 9))
         ;; Lent and Holy Week
         ((= j (- e 46)) (c "Aschermittwoch" 'T 2))
         ((= j (- e 7)) (c "Palmsonntag" 'S 2))
         ((= j (- e 3)) (c "Gründonnerstag" 'T 1))
         ((= j (- e 2)) (c "Karfreitag" 'T 1))
         ((= j (- e 1)) (c "Karsamstag" 'T 1))
         ((and (eq? season 'lent) (sunday? j))
          (c (string-append (nth n)
                            "Fastensonntag"
                            (if (= n 4) " (Laetare)" ""))
             'S
             2))
         ((and (eq? season 'lent) (= n 6))
          (c (string-append (vector-ref weekday-names (wd j)) " der Karwoche")
             'T
             2))
         ((eq? season 'lent) (c #f 'W 9))
         ;; Easter time
         ((= j e)
          (c "Ostersonntag – Hochfest der Auferstehung des Herrn" 'H 1))
         ((= j (+ e 1)) (c "Ostermontag" 'T 2))
         ((and (> j e) (< j (+ e 7)))
          (c (string-append (vector-ref weekday-names (wd j))
                            " der Osteroktav")
             'T
             2))
         ((= j (+ e 7)) (c "2. Sonntag der Osterzeit – Weisser Sonntag" 'S 2))
         ((= j (+ e 39)) (c "Christi Himmelfahrt" 'H 2))
         ((= j (+ e 49)) (c "Pfingstsonntag" 'H 2))
         ((and (eq? season 'easter) (sunday? j))
          (c (string-append (nth n) "Sonntag der Osterzeit") 'S 2))
         ;; after Pentecost
         ;; Pfingstmontag keeps its own Mass in the German-speaking
         ;; area; Maria, Mutter der Kirche goes beside it
         ((= j (+ e 50)) (c "Pfingstmontag" 'T 9))
         ((= j (+ e 56)) (c "Dreifaltigkeitssonntag" 'H 3))
         ((= j (+ e 60)) (c "Fronleichnam" 'H 3))
         ((= j (+ e 68)) (c "Heiligstes Herz Jesu" 'H 3))
         ((= j (- (advent1 y) 7))
          (c "Christkönigssonntag – Christus, König der Welt" 'H 3))
         ;; Ordinary Time
         ((and (eq? season 'ordinary) (sunday? j))
          (c (string-append (nth n) "Sonntag im Jahreskreis") 'S 6))
         (else (c #f 'W 13)))))

    ;; ---- the sanctorale ----
    ;;
    ;; liturgy-data's entries: (id layer month day rank name). Layers
    ;; build on each other (general < de-region < ch < chur); an entry
    ;; with the id of one in a lower layer replaces it (another day,
    ;; rank or name), rank - removes it. Movable entries have month 0
    ;; and in day the offset from Easter.

    (define sanctorale-levels
      ;; the choices offered: level -> layers included
      '((0 . ())
        (1 . (general))
        (2 . (general de-region))
        (3 . (general de-region ch chur))))

    (define (layers-of level)
      (let ((p (assv level sanctorale-levels))) (if p (cdr p) '())))

    (define (merged-entries level)
      ;; the entries of the layers of level, later layers overriding
      (let loop ((ls (layers-of level))
                 (acc '()))
        (if (null? ls)
            (filter (lambda (e) (not (eq? (list-ref e 4) '-))) (reverse acc))
            (loop (cdr ls)
                  (let add ((es (filter (lambda (e) (eq? (cadr e) (car ls)))
                                        sanctorale-data))
                            (acc acc))
                    (if (null? es)
                        acc
                        (add (cdr es)
                             (cons (car es)
                                   (filter
                                    (lambda (x)
                                      (not (eq? (car x) (car (car es)))))
                                    acc)))))))))

    (define merged-cache '())

    (define (entries-for level)
      (let ((hit (assv level merged-cache)))
        (if hit
            (cdr hit)
            (let ((es (merged-entries level)))
              (set! merged-cache (cons (cons level es) merged-cache))
              es))))

    (define general-ids
      (map car (filter (lambda (e) (eq? (cadr e) 'general)) sanctorale-data)))

    (define (entry-prec e)
      ;; general (and moved general) celebrations rank above proper ones
      (let ((proper? (not (memq (car e) general-ids))))
        (case (list-ref e 4)
          ((H) (if proper? 4 3))
          ((F)
           (cond ((memq (car e) lord-feasts) 5)
                 (proper? 8)
                 (else 7)))
          ;; the movable Marian memorials displace the other memorials of
          ;; their day (Notifikation 24.3.2018, Direktorium)
          ((G)
           (cond ((memq (car e) '(maria-mutter-kirche herz-mariae)) 9.5)
                 (proper? 11)
                 (else 10)))
          (else 12))))

    (define (entry-jdn e y)
      (if (= (caddr e) 0)
          (+ (easter-jdn y) (list-ref e 3))
          (jdn y (caddr e) (list-ref e 3))))

    (define (entry->c e)
      (c (list-ref e 5) (list-ref e 4) (entry-prec e) (car e)))

    ;; ---- a year's saints, with impeded Hochfeste transferred ----

    (define (impeded? j h others)
      ;; is Hochfest h on day j outranked by the day or another Hochfest?
      (< (apply min
                (c-prec (temporale j))
                (map c-prec
                     (filter (lambda (o)
                               (and (eq? (c-rank o) 'H) (not (eq? o h))))
                             others)))
         (c-prec h)))

    (define (transfer-target j h y)
      ;; Hl. Josef in Holy Week: the Saturday before Palm Sunday; the
      ;; Annunciation in Holy Week or the Easter octave: the Monday
      ;; after the second Sunday of Easter; any other: the next day not
      ;; taken by a day of precedence 1-8
      (let ((e (easter-jdn y)))
        (cond ((and (eq? (c-id h) 'josef) (>= j (- e 7)) (< j e)) (- e 8))
              ((and (eq? (c-id h) 'verkuendigung)
                    (>= j (- e 7))
                    (<= j (+ e 7)))
               (+ e 8))
              (else (let next ((k (+ j 1)))
                      (if (<= (c-prec (temporale k)) 8) (next (+ k 1)) k))))))

    (define (year-saints y level)
      ;; -> alist jdn -> celebrations of that day in year y
      (let* ((es (entries-for level))
             (placed (map (lambda (e) (cons (entry-jdn e y) (entry->c e)))
                          (filter (lambda (e)
                                    (not
                                     (and (= (caddr e) 2)
                                          (= (list-ref e 3) 29)
                                          (not (leap? y)))))
                                  es)))
             (on (lambda (j)
                   (map cdr (filter (lambda (p) (= (car p) j)) placed)))))
        (map (lambda (p)
               (let ((j (car p))
                     (h (cdr p)))
                 (if (and (eq? (c-rank h) 'H) (impeded? j h (on j)))
                     (cons (transfer-target j h y) h)
                     p)))
             placed)))

    (define (leap? y)
      (and (= 0 (modulo y 4))
           (or (not (= 0 (modulo y 100))) (= 0 (modulo y 400)))))

    (define year-cache '())

    (define (saints-on j level)
      (if (= level 0)
          '()
          (let* ((y (car (jdn->ymd j)))
                 (key (list y level (epiphany-on-sunday)))
                 (hit (assoc key year-cache))
                 (table (if hit
                            (cdr hit)
                            (let ((t (year-saints y level)))
                              (set! year-cache
                                    (cons
                                     (cons key t)
                                     (if (> (length year-cache) 16)
                                         (list-head year-cache 16)
                                         year-cache)))
                              t))))
            (map cdr (filter (lambda (p) (= (car p) j)) table)))))

    (define (list-head l k)
      (if (or (= k 0) (null? l))
          '()
          (cons (car l) (list-head (cdr l) (- k 1)))))

    (define (any-prec? p cs)
      (and (pair? cs) (or (= (c-prec (car cs)) p) (any-prec? p (cdr cs)))))

    (define (sort-by-prec cs)
      (let loop ((cs cs) (out '()))
        (if (null? cs)
            out
            (loop (cdr cs)
                  (let ins ((o out))
                    (cond ((null? o) (list (car cs)))
                          ((< (c-prec (car cs)) (c-prec (car o)))
                           (cons (car cs) o))
                          (else (cons (car o) (ins (cdr o))))))))))

    (define (liturgical-day ymd level . epi)
      (parameterize ((epiphany-on-sunday (and (pair? epi) (car epi))))
        (liturgical-day* ymd level)))

    (define (liturgical-day* ymd level)
      "The day in the church year: an alist with
       title  - the celebration of the day (a Sunday, Hochfest, Fest,
                Gedenktag or privileged day), or #f on a plain weekday;
       rank   - its rank: H F G g S T, or W;
       others - further celebrations that may be kept that day, as
                (name . rank) pairs (optional memorials, memorials that
                become commemorations in Lent and 17.-24.12.);
       source - temporale (the church year) or sanctorale (a saint);
       plus season, week, label, short and psalter as in
       liturgical-week.
       level: 0 no saints, 1 general calendar, 2 also the German-
       speaking region, 3 also Switzerland and the diocese of Chur."
      (let* ((j (apply jdn ymd))
             (t (temporale j))
             (all (sort-by-prec (saints-on j level)))
             (best-saint (and (pair? all) (car all)))
             (privileged? (= (c-prec t) 9))
             ;; an optional memorial never becomes the day's celebration:
             ;; it is an option beside the weekday
             (winner (if (and best-saint
                              (< (c-prec best-saint) (c-prec t))
                              (not (eq? (c-rank best-saint) 'g)))
                         best-saint
                         t))
             (others (cond
                      ;; memorials in Lent, 17.-24.12. and the Christmas
                      ;; octave: commemorations (on Pfingstmontag only
                      ;; Maria, Mutter der Kirche)
                      ((and privileged? (eq? winner t))
                       (let
                           ((ms (filter (lambda (s) (memq (c-rank s) '(G g)))
                                        all)))
                         (if (any-prec? 9.5 ms)
                             (filter (lambda (s) (= (c-prec s) 9.5)) ms)
                             ms)))
                      ;; a weekday or memorial: the optional memorials beside it
                      ((>= (c-prec winner) 10)
                       (filter (lambda (s)
                                 (and (not (eq? s winner))
                                      (eq? (c-rank s) 'g)
                                      (not (eq? (c-rank winner) 'G))))
                               all))
                      (else '()))))
        `((title . ,(c-name winner))
          (source . ,(if (eq? winner t) 'temporale 'sanctorale))
          (rank . ,(if (c-name winner) (c-rank winner) 'W))
          (others . ,(map (lambda (s) (cons (c-name s) (c-rank s))) others))
          ,@(liturgical-week* ymd))))))
