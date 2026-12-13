(define-library (dabsite views)
  (import (scheme base)
          (scheme cxr)
          (scm html builder)
          (scm net http response)
          (dabsite auth))
  (export html-response
          keymap-select-sxml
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
                                 nav-targets)))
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
             ;; body-html is either a string (legacy, from pages still
             ;; building to a port) or an SXML tree (new style). We
             ;; wrap strings in (raw …) so they pass through unescaped.
             (body-node (cond ((string? body-html) (raw body-html))
                              (else body-html))))
        (string-append (html->string (html5
                                      `(@ (lang ,lang))
                                      `(head
                                        (meta (@ (charset "utf-8")))
                                        (meta
                                         (@
                                          (name "viewport")
                                          (content
                                           "width=device-width, initial-scale=1")))
                                        (title ,title)
                                        (link
                                         (@ (rel "icon")
                                            (type "image/png")
                                            (href ,(static-url "icon.png"))))
                                        ;; theme.js runs synchronously so the chosen theme is
                                        ;; applied before first paint. Both scripts are same-
                                        ;; origin so the strict CSP (script-src 'self') is happy.
                                        (script
                                         (@ (src ,(static-url "theme.js"))))
                                        (link
                                         (@ (rel "stylesheet")
                                            (href ,(static-url "site.css"))))
                                        (script
                                         (@ (src ,(static-url "site.js"))
                                            (defer #t))))
                                      `(body (@ (class ,body-class))
                                             ,(nav-sxml req auth active title)
                                             (main ,body-node))))
                       "\n")))

    (define (html-response body)
      (make-http-response 200
                          '(("Content-Type" . "text/html; charset=utf-8"))
                          body))

    (define (render-error status msg)
      (make-http-response status
                          '(("Content-Type" . "text/html; charset=utf-8"))
                          (html->string
                           (html5 `(@ (lang ,(site-lang)))
                                  `(head
                                    (meta (@ (charset "utf-8")))
                                    (title "Fehler")
                                    (link
                                     (@ (rel "stylesheet")
                                        (href ,(static-url "site.css")))))
                                  `(body
                                    (main (h1 ,(number->string status))
                                          (p ,msg)))))))))
