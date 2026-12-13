(define-library (dabsite shortener)
  (import (scheme base)
          (scheme cxr)
          (srfi 13)
          (scm crypto)
          (scm database postgres)
          (scm html builder)
          (scm net http forms)
          (except (scm net http response) html-response)
          (scm net http route)
          (dabsite auth)
          (dabsite db)
          (dabsite util)
          (dabsite views))
  (export install-shortener-routes!
          ;; exposed for tests
          random-code
          valid-code?)
  (begin

    ;; ----- helpers -----

    (define base62-chars
      "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")

    (define code-length 6)

    (define (random-code)
      ;; 6 base62 characters → ~57 bits of entropy. Plenty for personal use.
      (let* ((bv (random-bytes code-length))
             (out (open-output-string)))
        (let loop ((i 0))
          (if (= i code-length)
              (get-output-string out)
              (begin
                (write-char (string-ref base62-chars
                                        (modulo (bytevector-u8-ref bv i) 62))
                            out)
                (loop (+ i 1)))))))

    (define (valid-code? s)
      ;; Mirror the DB constraint so we reject bad inputs before SQL runs.
      (let ((n (string-length s)))
        (and (> n 0)
             (<= n 32)
             (let loop ((i 0))
               (or (= i n)
                   (let ((c (string-ref s i)))
                     (and (or (and (char>=? c #\a) (char<=? c #\z))
                              (and (char>=? c #\A) (char<=? c #\Z))
                              (and (char>=? c #\0) (char<=? c #\9))
                              (char=? c #\-)
                              (char=? c #\_))
                          (loop (+ i 1)))))))))

    (define (valid-target? s)
      ;; Accept http(s) URLs only — protects against javascript: or data:
      ;; redirects sneaking in.
      (or (and (>= (string-length s) 7)
               (string=? (substring s 0 7) "http://"))
          (and (>= (string-length s) 8)
               (string=? (substring s 0 8) "https://"))))

    ;; ----- DB ops -----

    (define (lookup-code cfg code)
      ;; Returns the target string, or #f.
      (let
          ((rs (with-db cfg
                 (lambda (c)
                   (pg-result-rows (pg-query c
                                             "SELECT target FROM short_urls WHERE code = $1"
                                             code))))))
        (and (pair? rs) (vector-ref (car rs) 0))))

    (define (bump-hits! cfg code)
      ;; Best-effort counter. Wrap in guard so a transient failure doesn't
      ;; turn a successful redirect into a 5xx.
      (guard (exn (#t #f))
        (with-db cfg
          (lambda (c)
            (pg-exec c "UPDATE short_urls SET hits = hits + 1 WHERE code = $1"
                     code)))))

    (define (code-exists? cfg code)
      (let
          ((rs (with-db cfg
                 (lambda (c)
                   (pg-result-rows (pg-query c
                                             "SELECT 1 FROM short_urls WHERE code = $1 LIMIT 1"
                                             code))))))
        (pair? rs)))

    (define (allocate-code cfg)
      (let loop ((tries 0))
        (when (>= tries 20)
          (error "shortener: failed to allocate a unique random code"))
        (let ((c (random-code)))
          (if (code-exists? cfg c) (loop (+ tries 1)) c))))

    (define (insert! cfg code target note)
      (with-db cfg
        (lambda (c)
          (pg-exec c
                   "INSERT INTO short_urls (code, target, note) VALUES ($1, $2, $3)"
                   code target note))))

    (define (delete-code! cfg code)
      (with-db cfg
        (lambda (c)
          (pg-exec c "DELETE FROM short_urls WHERE code = $1" code))))

    (define (list-codes cfg)
      (with-db cfg
        (lambda (c)
          (pg-result->alist-list (pg-query
                                  c
                                  (string-append "SELECT code, target, note, "
                                                 "       hits::text AS hits, "
                                                 "       to_char(created_at, 'DD.MM.YYYY HH24:MI') AS created "
                                                 "FROM short_urls ORDER BY created_at DESC"))))))

    ;; ----- views -----

    (define (short-row-sxml e)
      (let ((code (row-field e "code"))
            (target (row-field e "target"))
            (note (row-field e "note"))
            (hits (row-field e "hits"))
            (created (row-field e "created")))
        `(tr (td (@ (class "code")) ,code)
             (td (@ (class "short"))
                 (a (@ (href ,(string-append "/s/" code))
                       (target "_blank")
                       (rel "noopener"))
                    ,(string-append "/s/" code)))
             (td (@ (class "url"))
                 (a (@ (href ,target) (target "_blank") (rel "noopener"))
                    ,target))
             (td (@ (class "note")) ,note)
             (td (@ (class "hits")) ,hits)
             (td (@ (class "created")) ,created)
             (td (@ (class "acts"))
                 (form (@ (method "post")
                          (action ,(string-append "/shortener/" code
                                                  "/delete"))
                          (class "inline")
                          (data-confirm "Diesen Kurzlink löschen?"))
                       (button (@ (class "linkish danger")) "Löschen"))))))

    ;; opt: an error message and the values sent, (target code note),
    ;; after a submission that was not accepted.
    (define (render-admin req auth cfg . opt)
      (let* ((entries (list-codes cfg))
             (msg (and (pair? opt) (car opt)))
             (vals (if (and (pair? opt) (pair? (cdr opt)))
                       (cadr opt)
                       '("" "" "")))
             (body `(,@(if msg `((p (@ (class "error box")) ,msg)) '())
                     (form (@ (method "post")
                              (action "/shortener")
                              (class "panel"))
                           (h2 "Neuer Kurzlink")
                           (label "Ziel-URL "
                                  (input
                                   (@ (type "url")
                                      (name "target")
                                      (value ,(car vals))
                                      (required #t)
                                      (placeholder "https://example.com/"))))
                           (label "Code (freiwillig) "
                                  (input
                                   (@ (type "text")
                                      (name "code")
                                      (value ,(cadr vals))
                                      (pattern "[A-Za-z0-9_-]{1,32}")
                                      (placeholder
                                       "sonst automatisch: 6 Zeichen"))))
                           (label "Notiz "
                                  (input
                                   (@ (type "text")
                                      (name "note")
                                      (value ,(caddr vals))
                                      (placeholder "wofür?"))))
                           (button (@ (type "submit")) "Hinzufügen"))
                     (table (@ (class "data mobile-cards links-list"))
                            (thead (tr (th "Code")
                                       (th "Kurz-URL")
                                       (th "Ziel")
                                       (th "Notiz")
                                       (th "Aufrufe")
                                       (th "Erstellt")
                                       (th)))
                            (tbody ,@(map short-row-sxml entries))))))
        (html-response (render-page req auth
                                    '((title . "Kurzlinks")
                                      (active . shortener)
                                      (body-class . "wide links-page"))
                                    (html->string body)))))

    ;; ----- routes -----

    (define (install-shortener-routes! router cfg auth)
      ;; Public redirect. No auth — anyone with the code follows the link.
      (router-add! router "GET" "/s/:code"
        (lambda (req params)
          (let* ((code (params-ref params "code"))
                 (target (and code
                              (valid-code? code)
                              (lookup-code cfg code))))
            (if (not target)
                (render-error 404 "Diesen Kurzlink gibt es nicht.")
                (begin
                  (bump-hits! cfg code)
                  (make-http-response 302
                                      (list (cons "Location" target)
                                            (cons "Cache-Control" "no-store"))
                                      ""))))))

      ;; Private admin.
      (router-add! router "GET" "/shortener"
        (require-auth auth (lambda (req params) (render-admin req auth cfg))))

      (router-add! router "POST" "/shortener"
        (require-auth auth
                      (lambda (req params)
                        (let* ((form (http-request-form req))
                               (raw (string-trim-both
                                     (form-ref form "code" "")))
                               (target (string-trim-both
                                        (form-ref form "target" "")))
                               (note (string-trim-both
                                      (form-ref form "note" "")))
                               (user-code? (not (string=? raw "")))
                               (retry (lambda (msg)
                                        (render-admin req auth cfg msg
                                                      (list target raw
                                                            note)))))
                          (cond ((string=? target "")
                                 (retry "Eine Ziel-URL ist nötig."))
                                ((not (valid-target? target))
                                 (retry "Das Ziel muss eine http(s)-URL sein."))
                                ((and user-code? (not (valid-code? raw)))
                                 (retry "Der Code darf nur A-Z, a-z, 0-9, - und _ enthalten (1–32 Zeichen)."))
                                (else (let
                                          ((code
                                            (if user-code?
                                                raw
                                                (allocate-code cfg))))
                                        (cond
                                         ((and user-code?
                                               (code-exists? cfg code))
                                          (retry
                                           (string-append "Der Code «" code
                                                          "» ist schon vergeben.")))
                                         (else
                                          (insert! cfg code target note)
                                          (make-http-response
                                           302
                                           (list
                                            (cons "Location" (flash-url "/shortener" "added")))
                                           ""))))))))))

      (router-add! router "POST" "/shortener/:code/delete"
        (require-auth auth
                      (lambda (req params)
                        (let ((code (params-ref params "code")))
                          (when (and code (valid-code? code))
                            (delete-code! cfg code))
                          (make-http-response
                           302
                           (list (cons "Location" (flash-url "/shortener" "deleted")))
                           ""))))))))
