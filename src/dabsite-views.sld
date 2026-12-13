(define-library (dabsite views)
  (import (scheme base)
          (scheme cxr)
          (scm html builder)
          (scm net http request)
          (scm net http response)
          (scm net http route)
          (dabsite auth))
  (export flash-url
          redirect-flash
          keymap-select-sxml
          toggle-label-sxml
          toggle-panel-sxml
          render-error
          render-page)
  (begin

    ;; ------------------------------------------------------------
    ;; Single shared layout. Pages call (render-page req auth opts body)
    ;; with a piece of body HTML; this wraps it with the same shell so the
    ;; nav, login state and stylesheet are consistent everywhere.
    ;;
    ;; opts is an alist; recognised keys:
    ;;   title         — page <title> (string)
    ;;   active        — symbol identifying the active nav entry: 'home, 'notes
    ;;   body-class    — extra class on <body>
    ;;   live          — #t: site.js sends the page's POST forms in the
    ;;                   background and swaps in the new <main> (no reload,
    ;;                   no jump); without JS they submit as usual
    ;;   lang          — BCP 47 language tag for <html lang="…">; falls
    ;;                   back to (site-lang). Use this on pages whose
    ;;                   primary text differs from the site default.
    ;;
    ;; Pages that still build their body the old way pass a string of
    ;; pre-rendered HTML and we splice it in via (raw …). New pages
    ;; should build SXML directly and pass that through; render-page
    ;; accepts either.
    ;; ------------------------------------------------------------

    ;; Keymap chooser for the text editors (textarea[data-editor]).
    ;; Hidden until site.js, which implements the bindings, un-hides it.
    (define (keymap-select-sxml)
      '(label (@ (class "keymap") (hidden #t))
              (span (@ (class "keymap-label")) "Tasten")
              (select (@ (data-keymap-select #t)
                         (aria-label "Tastenbelegung"))
                      (option (@ (value "standard")) "Standard")
                      (option (@ (value "emacs")) "Emacs")
                      (option (@ (value "vim")) "Vim"))))

;; Panels folded away on phones (filters, add forms): a button-like
    ;; label in the page head (⚙ or ＋) toggles a hidden checkbox that
    ;; shows the panel; on wider screens the label is hidden and the
    ;; panel always shown. kind is "filters" or "add"; id names the
    ;; checkbox and must be unique on the page.
    (define (toggle-label-sxml kind id label)
      `(label (@ (for ,id)
                 (class ,(string-append kind "-cog"))
                 (aria-label ,label)
                 (title ,label))
              ,(if (string=? kind "add") "＋" "⚙")))

    (define (toggle-panel-sxml kind id . body)
      `((input (@ (type "checkbox") (id ,id)
                  (class ,(string-append kind "-toggle"))))
        (div (@ (class ,(string-append kind "-wrap"))) ,@body)))

;; Flash messages: after a POST the handler redirects to a page with
    ;; ?ok=<key>; render-page shows the message for that key once, and
    ;; site.js removes the parameter from the address bar (so a reload or
    ;; a bookmark does not show it again). Only known keys show anything.
    (define flash-messages
      '(("saved" . "Gespeichert.")
        ("created" . "Angelegt.")
        ("added" . "Hinzugefügt.")
        ("recorded" . "Erfasst.")
        ("deleted" . "Gelöscht.")
        ("removed" . "Entfernt.")
        ("uploaded" . "Hochgeladen.")
        ("imported" . "Importiert.")
        ("voted" . "Danke! Deine Antwort ist gespeichert.")
        ("closed" . "Umfrage geschlossen.")
        ("reopened" . "Umfrage wieder geöffnet.")
        ("marked-read" . "Als gelesen markiert.")
        ("cleared" . "Erledigte Artikel entfernt.")
        ("renamed" . "Umbenannt.")
        ("skipped" . "Termin ausgelassen.")
        ("ended" . "Serie beendet.")
        ("refreshing" . "Wird aktualisiert.")
        ("updated" . "Geändert.")))

    (define (flash-url location key)
      (let loop ((i 0))
        (cond ((= i (string-length location))
               (string-append location "?ok=" key))
              ((char=? (string-ref location i) #\?)
               (string-append location "&ok=" key))
              (else (loop (+ i 1))))))

    (define (redirect-flash location key)
      (http-see-other (flash-url location key)))

    (define (flash-sxml req)
      (let* ((p (assoc "ok" (url-query-params (http-request-url req))))
             (m (and p (assoc (cdr p) flash-messages))))
        (if m
            `(p (@ (class "flash") (role "status")) ,(cdr m))
            "")))

    (define (opt-ref opts key default)
      (let ((p (assq key opts))) (if p (cdr p) default)))

    ;; Nav rendering ----------------------------------------------

    (define nav-targets
      ;; (path label active-key), in menu order
      '(("/" "Start" home)
        ("/calendar" "Kalender" calendar)
        ("/notes" "Notizen" notes)
        ("/diary" "Tagebuch" diary)
        ("/events" "Ereignisse" events)
        ("/files" "Dateien" files)
        ("/grocery" "Einkauf" grocery)
        ("/feeds" "Feeds" feeds)
        ("/pages" "Seiten" pages)
        ("/tracker" "Zeiterfassung" tracker)
        ("/shortener" "Links" shortener)
        ("/polls" "Umfragen" polls)))

    (define (nav-target active)
      (let loop ((ts nav-targets))
        (cond ((null? ts) #f)
              ((eq? (caddr (car ts)) active) (car ts))
              (else (loop (cdr ts))))))

    (define (nav-link-sxml entry active)
      (let ((href (car entry))
            (lbl (cadr entry))
            (key (caddr entry)))
        `(li (a (@ (href ,href) (class ,(if (eq? key active) "active" #f)))
                ,lbl))))

    ;; Inline SVGs for the theme toggle. They're static and complex;
    ;; (raw …) is the right tool, marking them as trusted output rather
    ;; than user content.
    (define theme-sun-svg
      (raw (string-append
            "<svg class=\"icon-sun\" viewBox=\"0 0 24 24\" width=\"18\" height=\"18\" "
            "fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" "
            "stroke-linecap=\"round\" stroke-linejoin=\"round\" aria-hidden=\"true\">"
            "<circle cx=\"12\" cy=\"12\" r=\"4\"/>"
            "<path d=\"M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41"
            "M2 12h2M20 12h2M4.93 19.07l1.41-1.41M17.66 6.34l1.41-1.41\"/>"
            "</svg>")))

    (define theme-moon-svg
      (raw (string-append
            "<svg class=\"icon-moon\" viewBox=\"0 0 24 24\" width=\"18\" height=\"18\" "
            "fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" "
            "stroke-linecap=\"round\" stroke-linejoin=\"round\" aria-hidden=\"true\">"
            "<path d=\"M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z\"/>"
            "</svg>")))

    ;; The menu toggle is a pure-CSS pattern: a hidden checkbox toggles
    ;; the sibling list via :checked + general-sibling. site.js closes
    ;; it on Escape and on clicks outside.
    (define hamburger-sxml
      `((input (@ (type "checkbox") (id "nav-toggle") (class "nav-toggle")))
        (label (@ (for "nav-toggle")
                  (class "nav-hamburger")
                  (aria-label "Menü")
                  (title "Menü"))
               (span (@ (class "hamburger") (aria-hidden "true"))
                     (span)
                     (span)
                     (span)))))

    ;; The top row names the current area (its label, linking to the
    ;; area's start page) next to the menu button, so the area pages
    ;; need no title of their own. Pages outside the areas (/p/<slug>)
    ;; show their title instead.
    (define (area-sxml active title)
      (let ((t (nav-target active)))
        (if t
            `(a (@ (class "area") (href ,(car t))) ,(cadr t))
            `(span (@ (class "area")) ,title))))

    (define (nav-sxml req auth active title)
      (let ((authed (authed? auth req)))
        `(nav (@ (class "top"))
              ,@(if authed
                    '()
                    `((div (@ (class "brand"))
                           (a (@ (href "/"))
                              (span "Damian")
                              " "
                              (span "Brunold")))))
              ;; Authed nav: menu button, current area, link list (a
              ;; dropdown). Unauthed view has no other destinations, so
              ;; the link list is omitted.
              ,@(if authed
                    `(,@hamburger-sxml
                      ,(area-sxml active title)
                      (ul (@ (class "links"))
                          ,@(map (lambda (e) (nav-link-sxml e active))
                                 nav-targets)
                          ;; ends the login on every device
                          (li (@ (class "sep"))
                              (form (@ (method "post")
                                       (action "/logout-everywhere")
                                       (data-confirm
                                        "Auf allen Geräten abmelden?"))
                                    (button (@ (type "submit")
                                               (class "menu-action"))
                                            "Überall abmelden")))))
                    '())
              ;; Theme toggle: shows whichever icon represents what
              ;; clicking will switch to; CSS swaps based on the
              ;; data-theme attribute that site.js maintains on <html>.
              (button (@ (id "theme-toggle")
                         (type "button")
                         (class "theme-toggle")
                         (aria-label "Hell/Dunkel umschalten")
                         (title "Hell/Dunkel umschalten"))
                      ,theme-sun-svg
                      ,theme-moon-svg)
              (div (@ (class "auth"))
                   ,(cond (authed `(form
                                    (@ (method "post") (action "/logout"))
                                    (button
                                     (@ (type "submit") (class "linkish"))
                                     "Abmelden")))
                          (else `(a (@ (href "/login")) "Anmelden")))))))

    ;; Page shell -------------------------------------------------

    (define (render-page req auth opts body-html)
      (let* ((title (opt-ref opts 'title "Damian Brunold"))
             (active (opt-ref opts 'active 'home))
             (body-class (opt-ref opts 'body-class #f))
             (lang (opt-ref opts 'lang (site-lang)))
             (live? (opt-ref opts 'live #f))
             ;; body-html is an SXML element, a list of nodes, or a
             ;; string of finished HTML (passed through unescaped).
             (body-nodes (cond ((string? body-html) (list (raw body-html)))
                               ((and (pair? body-html)
                                     (symbol? (car body-html)))
                                (list body-html))
                               (else body-html))))
        (string-append (html->string (html5
                                      `(@ (lang ,lang))
                                      (page-head-sxml title)
                                      `(body (@ (class ,body-class))
                                             ,(nav-sxml req auth active title)
                                             (main (@ (data-live ,live?))
                                                   ,(flash-sxml req)
                                                   ,@body-nodes))))
                       "\n")))

    ;; Error pages are standalone (no request at hand, so no nav), but
    ;; share the head and offer a way back: site.js turns the link into
    ;; history.back() when there is somewhere to go back to.
    (define (status-title status)
      (case status
        ((400) "Ungültige Eingabe")
        ((403) "Kein Zugriff")
        ((404) "Nicht gefunden")
        ((409) "Konflikt")
        ((413) "Zu gross")
        ((500) "Interner Fehler")
        (else "Fehler")))

    (define (render-error status msg)
      (make-http-response status
                          '(("Content-Type" . "text/html; charset=utf-8"))
                          (html->string
                           (html5 `(@ (lang ,(site-lang)))
                                  (page-head-sxml (status-title status))
                                  `(body
                                    (main (@ (class "error-page"))
                                          (h1 ,(status-title status)
                                              " "
                                              (span (@ (class "status"))
                                                    ,(number->string status)))
                                          (p ,msg)
                                          (p (@ (class "error-actions"))
                                             (a (@ (class "btn")
                                                   (href "/")
                                                   (data-history-back #t))
                                                "← Zurück")
                                             " "
                                             (a (@ (href "/")) "Zur Startseite"))))))))))
