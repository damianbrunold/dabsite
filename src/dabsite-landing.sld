(define-library (dabsite landing)
  (import (scheme base)
          (srfi 13)
          (scm database postgres)
          (scm html builder)
          (scm markdown)
          (scm net http forms)
          (except (scm net http response) html-response)
          (scm net http route)
          (dabsite auth)
          (dabsite db)
          (dabsite util)
          (dabsite views))
  (export install-landing-routes!)
  (begin

    ;; ------------------------------------------------------------
    ;; Pages are keyed by short slugs. The home page lives at "home" and
    ;; is rendered at "/". All other slugs live under "/p/:slug".
    ;; ------------------------------------------------------------

    (define (page-by-slug cfg slug)
      ;; Returns alist or #f.
      (let*
          ((rows (with-db cfg
                   (lambda (c)
                     (pg-result->alist-list
                      (pg-query c
                                "SELECT slug, title, format, source, html_cache FROM pages WHERE slug = $1 LIMIT 1"
                                slug))))))
        (if (pair? rows) (car rows) #f)))

    (define (list-pages cfg)
      (with-db cfg
        (lambda (c)
          (pg-result->alist-list (pg-query c
                                           "SELECT slug, title, to_char(updated_at, 'DD.MM.YYYY HH24:MI') AS updated FROM pages ORDER BY slug")))))

    (define (valid-slug? s)
      ;; Lowercase letters, digits, hyphen, underscore. 1..40 chars.
      ;; Excludes `home` from being created by URL because the home page
      ;; is the implicit / route — but the editor uses `home` directly,
      ;; so it's fine here. We just block weird characters.
      (and (string? s)
           (let ((n (string-length s)))
             (and (> n 0)
                  (<= n 40)
                  (let loop ((i 0))
                    (cond ((= i n) #t)
                          (else (let ((c (string-ref s i)))
                                  (cond
                                   ((or (and (char>=? c #\a) (char<=? c #\z))
                                        (and (char>=? c #\0) (char<=? c #\9))
                                        (char=? c #\-)
                                        (char=? c #\_))
                                    (loop (+ i 1)))
                                   (else #f))))))))))

    (define (page-field page key)
      (let ((p (assoc key page))) (if p (cdr p) "")))

    (define (render-page-source format source)
      (if (string=? format "html") source (markdown->html source)))

    (define (save-page! cfg slug title format source)
      (let ((html (render-page-source format source)))
        (with-db cfg
          (lambda (c)
            (pg-exec c
                     (string-append
                      "INSERT INTO pages (slug, title, format, source, html_cache, updated_at) "
                      "VALUES ($1, $2, $3, $4, $5, now()) "
                      "ON CONFLICT (slug) DO UPDATE SET "
                      "title = EXCLUDED.title, " "format = EXCLUDED.format, "
                      "source = EXCLUDED.source, "
                      "html_cache = EXCLUDED.html_cache, "
                      "updated_at = now()")
                     slug
                     title
                     format
                     source
                     html)))))

    (define (cached-or-render cfg page)
      ;; If html_cache is empty (e.g. seeded row), render and persist.
      (let ((cached (page-field page "html_cache"))
            (source (page-field page "source"))
            (format (page-field page "format")))
        (if (non-empty-string? cached)
            cached
            (let ((html (render-page-source format source)))
              (with-db cfg
                (lambda (c)
                  (pg-exec c
                           "UPDATE pages SET html_cache = $1, updated_at = now() WHERE slug = $2"
                           html
                           (page-field page "slug"))))
              html))))

    ;; --- views ---

    (define (render-page-view req auth cfg slug active)
      (let ((page (page-by-slug cfg slug)))
        (cond ((not page) (render-error 404 "Seite nicht gefunden."))
              (else (let* ((title (page-field page "title"))
                           (html (cached-or-render cfg page))
                           (body `(article
                                   (@ (class "page"))
                                   ,(raw html)
                                   ,@(if
                                      (authed? auth req)
                                      `((p
                                         (@ (class "page-actions"))
                                         (a
                                          (@
                                           (href
                                            ,(string-append "/edit/" slug))
                                           (data-edit-shortcut #t)
                                           (aria-keyshortcuts "F2")
                                           (title
                                            "Bearbeiten (F2 oder C-x C-f)"))
                                          "Bearbeiten")))
                                      '()))))
                      (html-response (render-page
                                      req
                                      auth
                                      (list (cons 'title title)
                                            (cons 'active active)
                                            (cons 'lang "de"))
                                      (html->string body))))))))

    (define (render-edit-view req auth cfg slug)
      (let* ((existing (page-by-slug cfg slug))
             (title (if existing
                        (page-field existing "title")
                        (if (string=? slug "home") "Damian Brunold" slug)))
             (format (if existing (page-field existing "format") "markdown"))
             (source (if existing (page-field existing "source") ""))
             (cancel-href (if (string=? slug "home")
                              "/"
                              (string-append "/p/" slug)))
             ;; Same full-viewport layout as the note editor: a toolbar
             ;; (title, format, keymap, Save, Cancel), the source
             ;; textarea taking the rest, a status line. site.js binds
             ;; the textarea (data-editor) to Emacs/Vim keys.
             (body `((form (@ (method "post")
                              (action ,(string-append "/edit/" slug))
                              (class "page-edit editor-form")
                              (data-editor-saved ,cancel-href))
                           (div (@ (class "editor-bar"))
                                (h1 ,slug)
                                (input (@ (type "text")
                                          (name "title")
                                          (value ,title)
                                          (aria-label "Titel")
                                          (placeholder "Titel")
                                          (required #t)))
                                (select
                                 (@ (name "format") (aria-label "Format"))
                                 (option
                                  (@ (value "markdown")
                                     (selected ,(string=? format "markdown")))
                                  "Markdown")
                                 (option
                                  (@ (value "html")
                                     (selected ,(string=? format "html")))
                                  "HTML-Fragment"))
                                (span (@ (class "spacer")))
                                ,(keymap-select-sxml)
                                (button (@ (type "submit")) "Speichern")
                                (a (@ (href ,cancel-href)
                                      (data-editor-cancel #t))
                                   "Abbrechen"))
                           (textarea (@ (name "source")
                                        (aria-label "Quelltext")
                                        (spellcheck "false")
                                        (data-editor #t)
                                        (autofocus #t)
                                        (required #t))
                                     ,source)
                           (div (@ (class "editor-status"))
                                (span (@ (class "mode")
                                         (data-editor-mode #t))))))))
        (html-response (render-page req auth
                                    (list
                                     (cons
                                      'title
                                      (string-append "Bearbeiten: " slug))
                                     (cons
                                      'active
                                      (if (string=? slug "home") 'home #f))
                                     (cons 'body-class "editor full-editor"))
                                    (html->string body)))))

    (define (page-row-sxml row)
      (let* ((slug (page-field row "slug"))
             (title (page-field row "title"))
             (updated (page-field row "updated"))
             (view-href (if (string=? slug "home")
                            "/"
                            (string-append "/p/" slug)))
             (display-title (if (string=? title "") slug title)))
        `(li (a (@ (class "row") (href ,view-href))
                (span (@ (class "name")) ,display-title)
                (span (@ (class "meta"))
                      ,slug
                      " "
                      ,(raw "&middot;")
                      " geändert "
                      ,updated))
             " "
             (a (@ (class "linkish") (href ,(string-append "/edit/" slug)))
                "bearbeiten")
             ,@(if (string=? slug "home")
                   '()
                   `(" "
                     (form (@ (method "post")
                              (action ,(string-append "/pages/" slug
                                                      "/delete"))
                              (class "inline")
                              (data-confirm "Diese Seite löschen?"))
                           (button (@ (class "linkish danger"))
                                   "löschen")))))))

    (define (render-index req auth cfg)
      (let* ((rows (list-pages cfg))
             (body `((form (@ (method "post")
                              (action "/pages")
                              (class "grocery-new"))
                           (input (@ (type "text")
                                     (name "slug")
                                     (required #t)
                                     (maxlength "40")
                                     (pattern "[a-z0-9_-]+")
                                     (placeholder
                                      "neues Kürzel (a-z, 0-9, -, _)")))
                           (button (@ (type "submit")) "Erstellen / öffnen"))
                     ,(cond ((null? rows)
                             `(p (@ (class "empty")) "Noch keine Seiten."))
                            (else `(ul (@ (class "grocery-lists"))
                                       ,@(map page-row-sxml rows)))))))
        (html-response (render-page req auth
                                    '((title . "Seiten") (active . pages))
                                    (html->string body)))))

    (define (delete-page! cfg slug)
      (with-db cfg
        (lambda (c) (pg-exec c "DELETE FROM pages WHERE slug = $1" slug))))

    (define (handle-edit-save req params cfg auth)
      (let* ((slug (params-ref params "slug"))
             (form (http-request-form req))
             (title (form-ref form "title" ""))
             (format (form-ref form "format" "markdown"))
             (source (form-ref form "source" "")))
        (if (or (not (non-empty-trimmed? slug))
                (not (non-empty-trimmed? title)))
            (render-error 400 "Kürzel und Titel sind nötig.")
            (begin
              (save-page! cfg slug title format source)
              (make-http-response 302
                                  (list
                                   (cons
                                    "Location"
                                    (if (string=? slug "home")
                                        "/"
                                        (string-append "/p/" slug))))
                                  "")))))

    ;; --- route registration ---

    (define (install-landing-routes! router cfg auth)
      (router-add! router "GET" "/"
        (lambda (req params) (render-page-view req auth cfg "home" 'home)))

      (router-add! router "GET" "/p/:slug"
        (lambda (req params)
          (render-page-view req auth cfg (params-ref params "slug") #f)))

      (router-add! router "GET" "/edit/:slug"
        (require-auth auth
                      (lambda (req params)
                        (let ((slug (params-ref params "slug")))
                          (cond ((not (valid-slug? slug))
                                 (render-error 400 "Ungültiges Kürzel."))
                                (else (render-edit-view req auth cfg
                                                        slug)))))))

      (router-add! router "POST" "/edit/:slug"
        (require-auth auth
                      (lambda (req params)
                        (let ((slug (params-ref params "slug")))
                          (cond ((not (valid-slug? slug))
                                 (render-error 400 "Ungültiges Kürzel."))
                                (else (handle-edit-save req params cfg
                                                        auth)))))))

      ;; Pages index — authed.
      (router-add! router "GET" "/pages"
        (require-auth auth (lambda (req params) (render-index req auth cfg))))

      ;; "New page" form posts here. Just redirects to /edit/<slug> after
      ;; validating; the actual row is created when /edit/<slug> is saved.
      (router-add! router "POST" "/pages"
        (require-auth auth
                      (lambda (req params)
                        (let* ((form (http-request-form req))
                               (slug (string-trim-both
                                      (form-ref form "slug" ""))))
                          (cond ((not (valid-slug? slug))
                                 (render-error 400
                                               "Das Kürzel darf nur a-z, 0-9, - und _ enthalten (1-40 Zeichen)."))
                                (else (make-http-response
                                       302
                                       (list
                                        (cons "Location"
                                              (string-append "/edit/" slug)))
                                       "")))))))

      (router-add! router "POST" "/pages/:slug/delete"
        (require-auth auth
                      (lambda (req params)
                        (let ((slug (params-ref params "slug")))
                          (cond ((not (valid-slug? slug))
                                 (render-error 400 "Ungültiges Kürzel."))
                                ((string=? slug "home")
                                 (render-error 400
                                               "Die Startseite kann nicht gelöscht werden."))
                                (else (delete-page! cfg slug)
                                      (make-http-response
                                       302
                                       (list (cons "Location" "/pages"))
                                       ""))))))))))
