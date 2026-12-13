(define-library (dabsite tracker)
  (import (scheme base)
          (scheme char)
          (except (srfi 1) delete!)
          (srfi 13)
          (scm database postgres)
          (scm html builder)
          (scm net http forms)
          (scm net http request)
          (except (scm net http response) html-response)
          (scm net http route)
          (scm uri)
          (dabsite auth)
          (dabsite db)
          (dabsite util)
          (dabsite views))
  (export install-tracker-routes!
          ;; exposed for tests
          csv-escape
          csv-row
          format-minutes
          parse-minutes
          split-topics)
  (begin

    ;; ============================================================
    ;; Pure helpers (no DB)
    ;; ============================================================

    (define (format-minutes n)
      ;; n is non-negative integer. Returns "H:MMh".
      (let* ((h (quotient n 60))
             (m (modulo n 60))
             (h-str (number->string h))
             (m-str (number->string m)))
        (string-append h-str ":"
                       (if (< m 10) (string-append "0" m-str) m-str)
                       "h")))

    (define (parse-minutes s)
      ;; Accepts "90", "1:30", "1h30", "2h", "45m". Returns integer
      ;; minutes ≥ 0, or #f on failure.
      (cond ((or (not (string? s)) (string=? (string-trim-both s) "")) #f)
            (else (let ((s (string-trim-both s)))
                    (cond
                     ;; H:MM
                     ((string-index s #\:)
                      (let* ((idx (string-index s #\:))
                             (h (string->number (substring s 0 idx)))
                             (m (string->number
                                 (substring s (+ idx 1) (string-length s)))))
                        (cond ((and h m
                                    (integer? h)
                                    (integer? m)
                                    (>= h 0)
                                    (>= m 0)
                                    (< m 60))
                               (exact (+ (* h 60) m)))
                              (else #f))))
                     ;; "1h30", "1h", "1.5h"
                     ((string-index s #\h)
                      (let* ((idx (string-index s #\h))
                             (h (string->number (substring s 0 idx)))
                             (rest (substring s (+ idx 1) (string-length s))))
                        (cond ((not (and h (real? h) (>= h 0))) #f)
                              ((string=? rest "")
                               (let ((total (* h 60)))
                                 (cond ((and (integer? total) (exact? total))
                                        total)
                                       (else (exact (round total))))))
                              ;; Fractional hours can't be combined with an explicit
                              ;; minutes tail.
                              ((not (integer? h)) #f)
                              (else (let ((m (string->number rest)))
                                      (cond
                                       ((and m (integer? m) (>= m 0) (< m 60))
                                        (exact (+ (* h 60) m)))
                                       (else #f)))))))
                     ;; "45m"
                     ((let ((n (string-length s)))
                        (and (> n 0) (char=? (string-ref s (- n 1)) #\m)))
                      (let
                          ((m (string->number
                               (substring s 0 (- (string-length s) 1)))))
                        (and m (integer? m) (>= m 0) (exact m))))
                     ;; plain integer = minutes
                     (else (let ((n (string->number s)))
                             (and n (integer? n) (>= n 0) (exact n)))))))))

    (define (csv-escape s)
      ;; If the field contains , or " or newlines, wrap in quotes and
      ;; double internal quotes. Otherwise return as-is.
      (cond ((not (string? s)) "")
            ((or (string-index s #\,)
                 (string-index s #\")
                 (string-index s #\newline)
                 (string-index s #\return))
             (let* ((n (string-length s))
                    (out (open-output-string)))
               (write-char #\" out)
               (let loop ((i 0))
                 (cond ((= i n) (write-char #\" out) (get-output-string out))
                       (else (let ((c (string-ref s i)))
                               (when (char=? c #\") (write-char #\" out))
                               (write-char c out)
                               (loop (+ i 1))))))))
            (else s)))

    (define (csv-row fields)
      (string-append (string-join (map csv-escape fields) ",") "\r\n"))

    (define (normalize-topic name)
      ;; Topic names on this instance are all lowercase; site.js mirrors this
      ;; via the form's data-topic-case attribute.
      (string-downcase name))

    (define (split-topics s)
      ;; Comma-separated topic names. Trims each, drops empties, normalizes
      ;; the case and drops the duplicates that leaves.
      (cond ((not (string? s)) '())
            (else (delete-duplicates (filter
                                      (lambda (x) (not (string=? x "")))
                                      (map
                                       (lambda (x)
                                         (normalize-topic
                                          (string-trim-both x)))
                                       (let ((n (string-length s)))
                                         (let loop ((i 0) (start 0) (acc '()))
                                           (cond
                                            ((= i n)
                                             (reverse
                                              (cons (substring s start n)
                                                    acc)))
                                            ((char=? (string-ref s i) #\,)
                                             (loop
                                              (+ i 1)
                                              (+ i 1)
                                              (cons (substring s start i)
                                                    acc)))
                                            (else
                                             (loop (+ i 1)
                                                   start
                                                   acc)))))))))))

    ;; ============================================================
    ;; DB helpers
    ;; ============================================================

    ;; --- topics ---

    (define (list-topics cfg include-archived?)
      (alist-rows cfg
                  (string-append "SELECT id::text AS id, name, "
                                 "       CASE WHEN archived THEN 'yes' ELSE 'no' END AS archived "
                                 "FROM tracker_topics "
                                 (if include-archived?
                                     ""
                                     "WHERE archived = false ")
                                 "ORDER BY name")))

    (define (create-topic! cfg name)
      (exec cfg
            (string-append
             "INSERT INTO tracker_topics (name) SELECT $1::text "
             "WHERE NOT EXISTS (SELECT 1 FROM tracker_topics "
             "                  WHERE lower(name) = lower($1))")
            (list name)))

    (define (toggle-topic-archived! cfg id)
      (exec cfg
            "UPDATE tracker_topics SET archived = NOT archived WHERE id = $1"
            (list id)))

    (define (delete-topic! cfg id)
      ;; Only deletes if no entries reference this topic — the FK is
      ;; RESTRICT on tracker_done_topics. If it's in use the user must
      ;; archive instead.
      (exec cfg "DELETE FROM tracker_topics WHERE id = $1" (list id)))

    ;; --- entries ---

    (define default-list-window-days 30)

    (define (build-where q topics from-d to-d apply-default-window?)
      ;; Returns (sql . params): WHERE expression text (without leading
      ;; WHERE) and the list of values referenced by its $N placeholders.
      ;; When apply-default-window? is true AND no explicit from-d is set,
      ;; the result is clamped to the last `default-list-window-days`.
      (let ((clauses (list "1=1"))
            (params '())
            (n 0))
        (define (add-param! v)
          (set! n (+ n 1))
          (set! params (append params (list v)))
          (string-append "$" (number->string n)))
        (when (and q (non-empty-trimmed? q))
          (set! clauses
                (cons (string-append "to_tsvector('simple', d.text) "
                                     "@@ plainto_tsquery('simple', "
                                     (add-param! q)
                                     ")")
                      clauses)))
        (when (pair? topics)
          (set! clauses
                (cons (string-append
                       "d.id IN (SELECT done_id FROM tracker_done_topics "
                       "         WHERE topic_id IN "
                       (add-param! (list->vector topics))
                       ")")
                      clauses)))
        (cond ((non-empty-string? from-d)
               (set! clauses
                     (cons (string-append "d.completed >= "
                                          (add-param! from-d)
                                          "::timestamptz")
                           clauses)))
              (apply-default-window? (set!
                                      clauses
                                      (cons
                                       (string-append
                                        "d.completed >= now() - interval '"
                                        (number->string
                                         default-list-window-days)
                                        " days'")
                                       clauses))))
        (when (non-empty-string? to-d)
          (set! clauses
                (cons (string-append "d.completed < ("
                                     (add-param! to-d)
                                     "::date + 1)::timestamptz")
                      clauses)))
        (cons (string-join clauses " AND ") params)))

    (define
        (list-entries cfg q topics from-d to-d apply-default-window? limit)
      (let ((where (build-where q topics from-d to-d apply-default-window?)))
        (alist-rows cfg
                    (string-append "SELECT d.id::text AS id, d.text AS text, "
                                   "       d.minutes::text AS minutes, "
                                   "       to_char(d.completed, 'YYYY-MM-DD HH24:MI') AS completed, "
                                   "       to_char(d.completed, 'DD.MM.YYYY HH24:MI') "
                                   "         AS completed_disp, "
                                   "       COALESCE(string_agg(t.name, ', ' ORDER BY t.name), '') AS topics "
                                   "FROM tracker_done d "
                                   "LEFT JOIN tracker_done_topics dt ON dt.done_id = d.id "
                                   "LEFT JOIN tracker_topics t ON t.id = dt.topic_id "
                                   "WHERE "
                                   (car where)
                                   " "
                                   "GROUP BY d.id "
                                   "ORDER BY d.completed DESC, d.id DESC "
                                   "LIMIT "
                                   (number->string limit))
                    (cdr where))))

    ;; The summary is always scoped to TODAY regardless of list filters.
    ;; Day boundary is taken at the postgres server's timezone.
    (define today-clause
      (string-append "d.completed >= date_trunc('day', now()) "
                     "AND d.completed < date_trunc('day', now()) + interval '1 day'"))

    (define (summary-totals cfg)
      ;; Returns alist with keys "total_minutes" and "n_entries". Each
      ;; entry counts ONCE regardless of how many topics it has.
      (let
          ((rs (alist-rows cfg
                           (string-append
                            "SELECT COALESCE(SUM(minutes), 0)::text AS total_minutes, "
                            "       COUNT(*)::text AS n_entries "
                            "FROM tracker_done d WHERE " today-clause))))
        (if (pair? rs)
            (car rs)
            '(("total_minutes" . "0") ("n_entries" . "0")))))

    (define (summary-by-topic cfg)
      ;; Returns alist rows with topic, total_minutes, entries for TODAY.
      ;; An entry with multiple topics contributes to each of its topics.
      (alist-rows cfg
                  (string-append
                   "SELECT COALESCE(t.name, '(kein Thema)') AS topic, "
                   "       SUM(d.minutes)::text AS total_minutes, "
                   "       COUNT(DISTINCT d.id)::text AS entries "
                   "FROM tracker_done d "
                   "LEFT JOIN tracker_done_topics dt ON dt.done_id = d.id "
                   "LEFT JOIN tracker_topics t ON t.id = dt.topic_id "
                   "WHERE " today-clause " "
                   "GROUP BY COALESCE(t.name, '(kein Thema)') "
                   "ORDER BY SUM(d.minutes) DESC NULLS LAST")))

    (define (create-entry! cfg text minutes completed-str topic-names)
      ;; completed-str: "YYYY-MM-DDTHH:MM" or "" for now().
      (with-db cfg
        (lambda (c)
          (with-pg-transaction c
            (lambda (c)
              (let* ((use-now? (or (not completed-str)
                                   (string=? completed-str "")))
                     (res (if use-now?
                              (pg-query c
                                        "INSERT INTO tracker_done (text, minutes, completed) VALUES ($1, $2, now()) RETURNING id"
                                        text minutes)
                              (pg-query c
                                        "INSERT INTO tracker_done (text, minutes, completed) VALUES ($1, $2, $3::timestamptz) RETURNING id"
                                        text minutes completed-str)))
                     (did (string->number
                           (vector-ref (car (pg-result-rows res)) 0))))
                ;; Topics — ensure each exists, then link.
                (for-each (lambda (name)
                            (let ((tid (ensure-topic-c! c name)))
                              (pg-exec c
                                       "INSERT INTO tracker_done_topics (done_id, topic_id) VALUES ($1, $2) ON CONFLICT DO NOTHING"
                                       did tid)))
                          topic-names)
                did))))))

    (define (ensure-topic-c! c name)
      ;; In-transaction variant of ensure-topic!.
      (let*
          ((sel (pg-result-rows (pg-query c
                                          "SELECT id FROM tracker_topics WHERE lower(name) = lower($1) ORDER BY id LIMIT 1"
                                          name))))
        (cond ((pair? sel) (string->number (vector-ref (car sel) 0)))
              (else (let
                        ((res (pg-query c
                                        "INSERT INTO tracker_topics (name) VALUES ($1) RETURNING id"
                                        name)))
                      (string->number (vector-ref (car (pg-result-rows res))
                                                  0)))))))

    ;; Edit in place. An empty completed-str keeps the time it had.
    (define (update-entry! cfg id text minutes completed-str topic-names)
      (with-db cfg
        (lambda (c)
          (with-pg-transaction c
            (lambda (c)
              (if (or (not completed-str) (string=? completed-str ""))
                  (pg-exec c
                           "UPDATE tracker_done SET text = $1, minutes = $2 WHERE id = $3"
                           text minutes id)
                  (pg-exec c
                           "UPDATE tracker_done SET text = $1, minutes = $2, completed = $3::timestamptz WHERE id = $4"
                           text minutes completed-str id))
              (pg-exec c "DELETE FROM tracker_done_topics WHERE done_id = $1"
                       id)
              (for-each (lambda (name)
                          (let ((tid (ensure-topic-c! c name)))
                            (pg-exec c
                                     "INSERT INTO tracker_done_topics (done_id, topic_id) VALUES ($1, $2) ON CONFLICT DO NOTHING"
                                     id tid)))
                        topic-names))))))

    (define (delete-entry! cfg id)
      (exec cfg "DELETE FROM tracker_done WHERE id = $1" (list id)))

    (define (find-entry-row cfg id)
      ;; Returns the same alist shape list-entries does, plus a separate
      ;; completed_iso suitable for <input type=datetime-local>.
      (let
          ((rs (alist-rows cfg
                           (string-append
                            "SELECT d.id::text AS id, d.text AS text, "
                            "       d.minutes::text AS minutes, "
                            "       to_char(d.completed, 'YYYY-MM-DD\"T\"HH24:MI') "
                            "         AS completed_iso, "
                            "       COALESCE(string_agg(t.name, ', ' ORDER BY t.name), '') "
                            "         AS topics " "FROM tracker_done d "
                            "LEFT JOIN tracker_done_topics dt ON dt.done_id = d.id "
                            "LEFT JOIN tracker_topics t ON t.id = dt.topic_id "
                            "WHERE d.id = $1 " "GROUP BY d.id")
                           (list id))))
        (and (pair? rs) (car rs))))

    (define (edit-when-string s)
      ;; Pass through; the SQL already formats the value as YYYY-MM-DDTHH:MM
      ;; which is what <input type="datetime-local"> expects.
      (or s ""))

    ;; ============================================================
    ;; Views
    ;; ============================================================

    (define (filters-sxml q topics-selected from-d to-d topics)
      `(form (@ (method "get") (action "/tracker") (class "toolbar"))
             (input (@ (type "search")
                       (name "q")
                       (placeholder "Text suchen")
                       (value ,(or q ""))))
             (input (@ (type "date") (name "from") (value ,(or from-d ""))))
             (input (@ (type "date") (name "to") (value ,(or to-d ""))))
             ;; Topic filter as checkbox pills, folded away until asked for.
             ;; The summary shows how many are active while it's closed.
             (details (@ (class "tracker-topic-filter"))
                      (summary "Nach Thema filtern"
                               ,(let
                                    ((n
                                      (length
                                       (filter
                                        (lambda (t)
                                          (member (row-field t "id")
                                                  topics-selected
                                                  string=?))
                                        topics))))
                                  (if (> n 0)
                                      (string-append " ("
                                                     (number->string n)
                                                     ")")
                                      "")))
                      (div (@ (class "tracker-topic-buttons"))
                           ,@(map (lambda (t)
                                    (let ((tid (row-field t "id")))
                                      `(label
                                        (@ (class "tracker-topic-pill"))
                                        (input
                                         (@
                                          (type "checkbox")
                                          (name "topic")
                                          (value ,tid)
                                          (checked
                                           ,(and
                                             (member tid topics-selected
                                                     string=?)
                                             #t))))
                                        (span ,(row-field t "name")))))
                                  topics)))
             (button (@ (type "submit")) "Übernehmen")
             (a (@ (class "sublink") (href "/tracker/topics")) "Themen")))

    (define (summary-sxml totals per-topic)
      (let* ((total-mins (or (string->number
                              (row-field totals "total_minutes"))
                             0))
             (n-entries (row-field totals "n_entries"))
             (entry-word (if (equal? n-entries "1") " Eintrag" " Einträge")))
        `(section (@ (class "tracker-summary"))
                  (h2 "Heute "
                      (span (@ (class "total"))
                            ,(format-minutes total-mins)
                            " · "
                            ,n-entries
                            ,entry-word))
                  ,@(if (null? per-topic)
                        '()
                        `((ul (@ (class "tracker-summary-list"))
                              ,@(map (lambda (s)
                                       (let
                                           ((mins
                                             (or
                                              (string->number
                                               (row-field s "total_minutes"))
                                              0)))
                                         `(li
                                           (span (@ (class "topic"))
                                                 ,(row-field s "topic"))
                                           (span (@ (class "mins"))
                                                 ,(format-minutes mins))
                                           (span (@ (class "count"))
                                                 ,(row-field s "entries")
                                                 ,(raw "&nbsp;")
                                                 ,(if (equal? (row-field s "entries")
                                                              "1")
                                                      "Eintrag"
                                                      "Einträge")))))
                                     per-topic)))))))

    (define (quick-add-sxml topics prefill)
      ;; prefill is an alist with keys 'text, 'minutes, 'topics, 'when,
      ;; and optionally 'id (editing that entry) and 'error (why the
      ;; last submission was not saved).
      (let ((pf-text (or (and prefill (assq-ref prefill 'text)) ""))
            (pf-minutes (or (and prefill (assq-ref prefill 'minutes)) ""))
            (pf-topics (or (and prefill (assq-ref prefill 'topics)) ""))
            (pf-when (or (and prefill (assq-ref prefill 'when)) ""))
            (edit-id (and prefill (assq-ref prefill 'id)))
            (err (and prefill (assq-ref prefill 'error))))
        `(form (@ (method "post")
                  (action "/tracker")
                  (class ,(if edit-id
                              "panel tracker-add editing"
                              "panel tracker-add"))
                  (data-tracker-add #t)
                  (data-topic-case "lower"))
               (h2 ,(if edit-id "Eintrag bearbeiten" "Neuer Eintrag"))
               ,@(if edit-id
                     `((input (@ (type "hidden") (name "id") (value ,edit-id))))
                     '())
               ,@(if err `((p (@ (class "error")) ,err)) '())
               (label (@ (class "tracker-what"))
                      "Was "
                      (textarea (@ (name "text")
                                   (required #t)
                                   (maxlength "1000")
                                   (rows "3")
                                   (autofocus #t)
                                   (placeholder
                                    "Was wurde gemacht? Präfixe: +thema / -thema, !90m oder !1:30, 20260616-1000"))
                                ,pf-text))
               (label "Dauer "
                      (input (@ (type "text")
                                (name "minutes")
                                (required #t)
                                (placeholder "90, 1:30, 45m")
                                (value ,pf-minutes))))
               (label "Themen "
                      (input (@ (type "text")
                                (name "topics")
                                (placeholder "kommagetrennt")
                                (value ,pf-topics))))
               (label "Wann (optional) "
                      (input (@ (type "datetime-local")
                                (name "completed")
                                (value ,pf-when))))
               ,(if edit-id
                    `(div (@ (class "actions"))
                          (button (@ (type "submit")) "Speichern")
                          (a (@ (href "/tracker")) "Abbrechen"))
                    `(button (@ (type "submit")) "Erfassen"))
               ;; Known topics as toggle buttons; site.js wires the clicks.
               (div (@ (class "tracker-topic-buttons")
                       (data-tracker-topics #t))
                    ,@(map (lambda (t)
                             (let ((name (row-field t "name")))
                               `(button
                                 (@ (type "button")
                                    (class "tracker-topic-btn")
                                    (data-topic ,name))
                                 ,name)))
                           topics)))))

    (define (assq-ref alist key)
      (let ((p (assq key alist)))
        (cond (p (cdr p))
              (else #f))))

    (define (entry-row-sxml e)
      (let ((id (row-field e "id"))
            (text (row-field e "text"))
            (tops (row-field e "topics"))
            (mins (or (string->number (row-field e "minutes")) 0))
            (when-s (row-field e "completed_disp")))
        `(tr (td (@ (class "when")) ,when-s)
             (td ,text)
             (td (@ (class "topics")) ,tops)
             (td (@ (class "r")) ,(format-minutes mins))
             (td (@ (class "acts"))
                 (a (@ (href ,(string-append "/tracker?edit=" id)))
                    "Bearbeiten")
                 " "
                 (form (@ (method "post")
                          (action ,(string-append "/tracker/" id "/delete"))
                          (class "inline")
                          (data-confirm "Diesen Eintrag löschen?"))
                       (button (@ (class "linkish danger")) "Löschen"))))))

    (define (entry-list-sxml entries)
      (cond ((null? entries) `(p (@ (class "empty")) "Keine Treffer."))
            (else `(table (@ (class "data tracker-list mobile-cards"))
                          (thead (tr (th "Wann")
                                     (th "Was")
                                     (th "Themen")
                                     (th (@ (class "r")) "Dauer")
                                     (th)))
                          (tbody ,@(map entry-row-sxml entries))))))

    (define
        (render-main req auth cfg q topics-selected from-d to-d all? prefill)
      (let* ((all-topics (list-topics cfg #t))
             (active (filter (lambda (t)
                               (string=? (row-field t "archived") "no"))
                             all-topics))
             (apply-window? (and (not all?)
                                 (or (not from-d) (string=? from-d ""))))
             (entries (list-entries cfg q
                                    (map string->number topics-selected)
                                    from-d
                                    to-d
                                    apply-window?
                                    500))
             (totals (summary-totals cfg))
             (per-topic (summary-by-topic cfg))
             (export-href (string-append
                           "/tracker/export.csv?"
                           (export-query q topics-selected from-d to-d all?)))
             (window-note (cond (apply-window?
                                 `(p (@ (class "tracker-window-note"))
                                     "Angezeigt: letzte "
                                     ,(number->string
                                       default-list-window-days)
                                     " Tage. "
                                     (a
                                      (@
                                       (href
                                        ,(string-append
                                          "/tracker?"
                                          (export-query q topics-selected
                                                        from-d to-d #t))))
                                      "Alle anzeigen")
                                     "."))
                                (else "")))
             (body `((header (@ (class "page-head"))
                             (a (@ (class "sublink") (href ,export-href))
                                "CSV exportieren")
                             ,(toggle-label-sxml "filters" "tracker-filters"
                                                 "Filter ein-/ausblenden"))
                     ,@(toggle-panel-sxml "filters" "tracker-filters"
                                          (filters-sxml q topics-selected
                                                        from-d to-d active))
                     ,(quick-add-sxml active prefill)
                     ,(summary-sxml totals per-topic)
                     ,window-note
                     ,(entry-list-sxml entries))))
        (html-response (render-page req auth
                                    '((title . "Zeiterfassung")
                                      (active . tracker)
                                      (body-class . "wide tracker-page"))
                                    (html->string body)))))

    (define (export-query q topics-selected from-d to-d all?)
      ;; Builds a query-string preserving the current filters for the CSV
      ;; export link.
      (let ((parts '()))
        (when (non-empty-string? q)
          (set! parts (cons (string-append "q=" (percent-encode q)) parts)))
        (when (non-empty-string? from-d)
          (set! parts
                (cons (string-append "from=" (percent-encode from-d)) parts)))
        (when (non-empty-string? to-d)
          (set! parts
                (cons (string-append "to=" (percent-encode to-d)) parts)))
        (for-each (lambda (t)
                    (set! parts
                          (cons (string-append "topic=" (percent-encode t))
                                parts)))
                  topics-selected)
        (when all? (set! parts (cons "all=1" parts)))
        (string-join (reverse parts) "&")))

    (define (topic-row-sxml t)
      (let* ((id (row-field t "id"))
             (name (row-field t "name"))
             (arch (row-field t "archived"))
             (archived? (string=? arch "yes")))
        `(tr (@ (class ,(if archived? "disabled" #f)))
             (td ,name)
             (td ,(if archived? "archiviert" "aktiv"))
             (td (@ (class "acts"))
                 (form (@ (method "post")
                          (action ,(string-append "/tracker/topics/" id
                                                  "/archive"))
                          (class "inline"))
                       (button (@ (class "linkish"))
                               ,(if archived? "Reaktivieren" "Archivieren")))
                 " "
                 (form (@ (method "post")
                          (action ,(string-append "/tracker/topics/" id
                                                  "/delete"))
                          (class "inline")
                          (data-confirm
                           "Dieses Thema löschen? Nur möglich, wenn kein Eintrag es verwendet."))
                       (button (@ (class "linkish danger")) "Löschen"))))))

    (define (render-topics-admin req auth cfg)
      (let* ((topics (list-topics cfg #t))
             (body `((header (@ (class "page-head"))
                             (h1 "Themen der Zeiterfassung")
                             (a (@ (class "back") (href "/tracker")) "← Zeiterfassung"))
                     (form (@ (method "post")
                              (action "/tracker/topics")
                              (class "toolbar"))
                           (input (@ (type "text")
                                     (name "name")
                                     (required #t)
                                     (placeholder "neues Thema")))
                           (button (@ (type "submit")) "Hinzufügen"))
                     (table (@ (class "data"))
                            (thead (tr (th "Name") (th "Status") (th)))
                            (tbody ,@(map topic-row-sxml topics))))))
        (html-response (render-page req auth
                                    '((title . "Themen der Zeiterfassung")
                                      (active . tracker)
                                      (body-class . "wide tracker-page"))
                                    (html->string body)))))

    ;; ============================================================
    ;; Routes
    ;; ============================================================

    (define (param-or req name default)
      ;; url-query-params already percent-decodes values (route lib).
      (let ((p (assoc name (url-query-params (http-request-url req)))))
        (cond ((and p (string? (cdr p))) (cdr p))
              (else default))))

    (define (params-all req name)
      ;; Returns all query-string values for the given key (?topic=1&topic=2).
      (filter-map (lambda (p)
                    (cond ((and (string=? (car p) name) (string? (cdr p)))
                           (cdr p))
                          (else #f)))
                  (url-query-params (http-request-url req))))

    (define (install-tracker-routes! router cfg auth)

      (router-add! router "GET" "/tracker"
        (require-auth auth
                      (lambda (req params)
                        (let* ((q (param-or req "q" ""))
                               (from-d (param-or req "from" ""))
                               (to-d (param-or req "to" ""))
                               (all? (string=? (param-or req "all" "") "1"))
                               (tops (params-all req "topic"))
                               (edit-id (string->number
                                         (param-or req "edit" "")))
                               (row (and edit-id
                                         (find-entry-row cfg edit-id)))
                               (prefill
                                (if row
                                    (list (cons 'id (number->string edit-id))
                                          (cons 'text (row-field row "text"))
                                          (cons 'minutes
                                                (row-field row "minutes"))
                                          (cons 'topics
                                                (row-field row "topics"))
                                          (cons 'when
                                                (edit-when-string
                                                 (row-field row
                                                            "completed_iso"))))
                                    '())))
                          (render-main req auth cfg
                                       (non-empty-or-false q)
                                       tops
                                       (non-empty-or-false from-d)
                                       (non-empty-or-false to-d)
                                       all?
                                       prefill)))))

      (router-add! router "POST" "/tracker"
        (require-auth auth
                      (lambda (req params)
                        (let* ((form (http-request-form req))
                               (id (string->number (form-ref form "id" "")))
                               (text (string-trim-both
                                      (form-ref form "text" "")))
                               (mins-raw (form-ref form "minutes" ""))
                               (mins (parse-minutes mins-raw))
                               (when-s (string-trim-both
                                        (form-ref form "completed" "")))
                               (topics-s (form-ref form "topics" ""))
                               (topic-names (split-topics topics-s))
                               (retry
                                (lambda (msg)
                                  (render-main req auth cfg #f '() #f #f #f
                                               `(,@(if id
                                                       `((id . ,(number->string id)))
                                                       '())
                                                 (text . ,text)
                                                 (minutes . ,mins-raw)
                                                 (topics . ,topics-s)
                                                 (when . ,when-s)
                                                 (error . ,msg))))))
                          (cond ((string=? text "")
                                 (retry "Bitte angeben, was gemacht wurde."))
                                ((not mins)
                                 (retry "Dauer nicht verstanden (z. B. 90, 1:30 oder 45m)."))
                                ((and id (not (find-entry-row cfg id)))
                                 (render-error 404 "Eintrag nicht gefunden."))
                                (id (update-entry! cfg id text mins when-s
                                                   topic-names)
                                    (redirect-flash "/tracker" "saved"))
                                (else (create-entry! cfg text mins when-s
                                                     topic-names)
                                      (redirect-flash "/tracker" "recorded")))))))

      ;; Old links posted here (and deleted the entry to refill the
      ;; form); now editing is a real update: just open the form.
      (router-add! router "POST" "/tracker/:id/edit"
        (require-auth auth
                      (lambda (req params)
                        (make-http-response
                         302
                         (list (cons "Location"
                                     (string-append "/tracker?edit="
                                                    (params-ref params "id"))))
                         ""))))

      (router-add! router "POST" "/tracker/:id/delete"
        (require-auth auth
                      (lambda (req params)
                        (let ((id (string->number (params-ref params "id"))))
                          (when id (delete-entry! cfg id))
                          (make-http-response
                           302
                           (list (cons "Location" (flash-url "/tracker" "deleted")))
                           "")))))

      ;; --- CSV export ---
      (router-add! router "GET" "/tracker/export.csv"
        (require-auth auth
                      (lambda (req params)
                        (let* ((q (param-or req "q" ""))
                               (from-d (param-or req "from" ""))
                               (to-d (param-or req "to" ""))
                               (all? (string=? (param-or req "all" "") "1"))
                               (tops (params-all req "topic"))
                               (apply-window?
                                (and (not all?) (string=? from-d "")))
                               (entries
                                (list-entries cfg
                                              (non-empty-or-false q)
                                              (map string->number tops)
                                              (non-empty-or-false from-d)
                                              (non-empty-or-false to-d)
                                              apply-window?
                                              10000))
                               (out (open-output-string)))
                          (write-string
                           (csv-row '("completed" "minutes" "topics" "text"))
                           out)
                          (for-each (lambda (e)
                                      (write-string
                                       (csv-row
                                        (list (row-field e "completed")
                                              (row-field e "minutes")
                                              (row-field e "topics")
                                              (row-field e "text")))
                                       out))
                                    entries)
                          (make-http-response
                           200
                           (list (cons "Content-Type"
                                       "text/csv; charset=utf-8")
                                 (cons "Content-Disposition"
                                       "attachment; filename=\"tracker.csv\""))
                           (get-output-string out))))))

      ;; --- Topics admin ---
      (router-add! router "GET" "/tracker/topics"
        (require-auth auth
                      (lambda (req params)
                        (render-topics-admin req auth cfg))))

      (router-add! router "POST" "/tracker/topics"
        (require-auth auth
                      (lambda (req params)
                        (let* ((form (http-request-form req))
                               (name (normalize-topic
                                      (string-trim-both
                                       (form-ref form "name" "")))))
                          (cond ((string=? name "")
                                 (render-error 400 "Name ist erforderlich."))
                                (else (create-topic! cfg name)
                                      (make-http-response
                                       302
                                       (list
                                        (cons "Location" (flash-url "/tracker/topics" "added")))
                                       "")))))))

      (router-add! router "POST" "/tracker/topics/:id/archive"
        (require-auth auth
                      (lambda (req params)
                        (let ((id (string->number (params-ref params "id"))))
                          (when id (toggle-topic-archived! cfg id))
                          (make-http-response
                           302
                           (list (cons "Location" (flash-url "/tracker/topics" "saved")))
                           "")))))

      (router-add! router "POST" "/tracker/topics/:id/delete"
        (require-auth auth
                      (lambda (req params)
                        (let ((id (string->number (params-ref params "id"))))
                          (when id
                            (guard (exn (#t #f)) (delete-topic! cfg id)))
                          (make-http-response
                           302
                           (list (cons "Location" (flash-url "/tracker/topics" "deleted")))
                           ""))))))))
