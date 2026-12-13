(define-library (dabsite auth)
  (import (scheme base)
          (scheme char)
          (scheme time)
          (srfi 18)
          (scm crypto)
          (scm crypto password)
          (scm html builder)
          (scm net http forms)
          (scm net http response)
          (scm net http route)
          (scm net http session)
          (scm net http static))
  (export auth-set-generation-store!
          auth?
          authed?
          install-auth-routes!
          login-cookie
          make-auth
          page-head-sxml
          require-auth
          set-site-lang!
          set-static-dir!
          site-lang
          static-url
          verify-passphrase)
  (begin

    ;; Site-wide default for <html lang="…">. server.scm sets this from
    ;; config at startup, before any request is served, so the set! is
    ;; race-free. Pages can override per-render via the 'lang opt.
    (define %site-lang "de")
    (define (site-lang) %site-lang)
    (define (set-site-lang! lang) (set! %site-lang lang))

    ;; Asset URLs with a ?v=<mtime> cache-buster, so the static handler
    ;; can let browsers cache them for good. build-router sets the
    ;; directory; until then (tests) URLs carry no version.
    (define %static-url (lambda (rel) (string-append "/static/" rel)))
    (define (set-static-dir! dir)
      (set! %static-url (make-static-url dir "/static")))
    (define (static-url rel) (%static-url rel))

    ;; auth holds the session cookie config and the passphrase hash.
;; The <head> every page shares, the login and error pages included:
    ;; viewport, favicon, theme.js (before paint, so the chosen theme
    ;; applies at once), stylesheet and the deferred site.js. Lives here
    ;; rather than in (dabsite views) because the login page needs it and
    ;; views imports this library.
    (define (page-head-sxml title)
      `(head
        (meta (@ (charset "utf-8")))
        (meta (@ (name "viewport")
                 (content "width=device-width, initial-scale=1")))
        (title ,title)
        (link (@ (rel "icon") (type "image/png")
                 (href ,(static-url "icon.png"))))
        (script (@ (src ,(static-url "theme.js"))))
        (link (@ (rel "stylesheet") (href ,(static-url "site.css"))))
        (script (@ (src ,(static-url "site.js")) (defer #t)))))

    ;; generation: sessions carry the generation they were issued in;
    ;; "Überall abmelden" increments it, which ends every session issued
    ;; before. bump-generation!: a procedure that persists the increment
    ;; and returns the new value (auth-set-generation-store!); without a
    ;; store the generation lives in memory only.
    (define-record-type auth
      (make-auth-record session passphrase-hash generation bump)
      auth?
      (session auth-session)
      (passphrase-hash auth-passphrase-hash)
      (generation auth-generation set-auth-generation!)
      (bump auth-bump set-auth-bump!))

    ;; current: the stored generation; bump!: a thunk that increments it
    ;; in the store and returns the new value.
    (define (auth-set-generation-store! auth current bump!)
      (set-auth-generation! auth current)
      (set-auth-bump! auth bump!))

    ;; cookie-secret: base64, or a list of them (newest first) while
    ;; rotating keys; a short or malformed one raises here, at startup.
    (define
        (make-auth cookie-name cookie-secret cookie-max-age passphrase-hash
                   secure-cookies?)
      (make-auth-record (make-session-config cookie-name cookie-secret
                                             cookie-max-age
                                             `((secure? . ,secure-cookies?)))
                        passphrase-hash
                        0
                        #f))

    ;; --- passphrase ---
    ;;
    ;; (scm crypto password): "pbkdf2$<iter>$<salt-b64>$<hash-b64>".

    (define (verify-passphrase auth pw)
      (password-verify pw (auth-passphrase-hash auth)))

    ;; --- session cookie ---
    ;;
    ;; The signed cookie (scm net http session) carries a stamp of the
    ;; passphrase hash: putting a new hash into config.scm ends every
    ;; existing session. Its lifetime (cookie-max-age) is enforced by the
    ;; token itself, not only by the browser, and it is renewed while in
    ;; use (require-auth), so it only runs out after that long without a
    ;; visit. It also carries the generation (see the record above) and
    ;; when it was issued.

    (define (passphrase-stamp auth)
      (base64-encode (bytevector-copy (sha256-hash
                                       (string->utf8
                                        (auth-passphrase-hash auth)))
                                      0
                                      12)))

    (define (now-seconds) (exact (floor (current-second))))

    (define (login-cookie auth)
      (session-set-cookie (auth-session auth)
                          `((pw . ,(passphrase-stamp auth))
                            (gen . ,(auth-generation auth))
                            (iat . ,(now-seconds)))))

    ;; The valid session in req, or #f.
    (define (current-session auth req)
      (let* ((s (session-ref (auth-session auth) req))
             (pw (and (pair? s) (assq 'pw s)))
             (gen (and (pair? s) (assq 'gen s))))
        (and pw
             (equal? (cdr pw) (passphrase-stamp auth))
             gen
             (eqv? (cdr gen) (auth-generation auth))
             s)))

    (define (authed? auth req) (and (current-session auth req) #t))

    ;; A session issued more than a day ago is renewed on the next
    ;; request, so an active login does not run out.
    (define renew-after (* 24 60 60))

    (define (renew? s)
      (let ((iat (assq 'iat s)))
        (or (not iat)
            (not (integer? (cdr iat)))
            (> (- (now-seconds) (cdr iat)) renew-after))))

    ;; --- responses ---

    (define (redirect to . headers)
      (make-http-response 303 (cons (cons "Location" to) headers) ""))

    ;; error: #f, or the message to show above the form
    (define (login-page-html error)
      (html->string (html5 `(@ (lang ,(site-lang)))
                           (page-head-sxml "Anmelden")
                           `(body (main
                                   (@ (class "login"))
                                   (h1 "Anmelden")
                                   ,@(if
                                      error
                                      `((p (@ (class "error")) ,error))
                                      '())
                                   (form
                                    (@ (method "post") (action "/login"))
                                    (label
                                     "Passphrase "
                                     (input
                                      (@ (type "password")
                                         (name "passphrase")
                                         (autocomplete "current-password")
                                         (autofocus #t)
                                         (required #t))))
                                    (button (@ (type "submit"))
                                            "Anmelden")))))))

    ;; --- login throttle ---
    ;;
    ;; At most max-failures wrong passphrases per window, counted for the
    ;; whole site (behind the proxy every client looks alike): beyond
    ;; that the login answers 429 at once, without checking. That caps
    ;; guessing at a few thousand a day while holding no worker thread
    ;; (a sleep per failure did, so parallel guesses stalled the site).
    ;; A locked-out owner still has the sessions already signed in.

    (define max-failures 10)
    (define failure-window 60)
    (define failures '())                ; times of recent failures
    (define failures-lock (make-mutex))

    (define (with-failures proc)
      (mutex-lock! failures-lock)
      (let* ((now (now-seconds))
             (recent (filter-recent failures now))
             (result (proc recent now)))
        (mutex-unlock! failures-lock)
        result))

    (define (filter-recent ts now)
      (let loop ((ts ts) (acc '()))
        (cond ((null? ts) (reverse acc))
              ((< (- now (car ts)) failure-window)
               (loop (cdr ts) (cons (car ts) acc)))
              (else (loop (cdr ts) acc)))))

    (define (login-locked?)
      (with-failures (lambda (recent now)
                       (set! failures recent)
                       (>= (length recent) max-failures))))

    (define (note-login-failure!)
      (with-failures (lambda (recent now)
                       (set! failures (cons now recent)))))

    ;; --- routes ---

    (define (install-auth-routes! router auth)
      (router-add! router "GET" "/login"
        (lambda (req params)
          (if (authed? auth req)
              (redirect "/")
              (html-response (login-page-html #f)))))

      (router-add! router "POST" "/login"
        (lambda (req params)
          (let ((pw (form-ref (http-request-form req) "passphrase" "")))
            (cond ((login-locked?)
                   (make-http-response
                    429
                    '(("Content-Type" . "text/html; charset=utf-8")
                      ("Retry-After" . "60"))
                    (login-page-html
                     "Zu viele Versuche. Bitte in einer Minute noch einmal.")))
                  ((verify-passphrase auth pw)
                   (redirect "/" (login-cookie auth)))
                  (else
                   (note-login-failure!)
                   (html-response (login-page-html "Falsche Passphrase.")))))))

      (router-add! router "POST" "/logout"
        (lambda (req params)
          (redirect "/" (session-clear-cookie (auth-session auth)))))

      ;; Ends every session, on every device: the generation moves on.
      (router-add! router "POST" "/logout-everywhere"
        (lambda (req params)
          (when (authed? auth req)
            (set-auth-generation! auth
                                  (if (auth-bump auth)
                                      ((auth-bump auth))
                                      (+ (auth-generation auth) 1))))
          (redirect "/login" (session-clear-cookie (auth-session auth))))))

    ;; --- middleware ---

    ;; Runs handler for a signed-in request, else redirects to /login.
    ;; Pages behind the login are private: no shared cache may keep
    ;; them, and the browser revalidates before reusing its copy
    ;; ("no-store" would also cost the back button its restored forms).
    ;; A session due for renewal gets a fresh cookie with the response.
    (define (require-auth auth handler)
      (lambda (req params)
        (let ((s (current-session auth req)))
          (if (not s)
              (redirect "/login")
              (let ((resp (handler req params)))
                (if (not (http-response? resp))
                    resp
                    (let* ((hs (http-response-headers resp))
                           (hs (if (has-header? hs "Cache-Control")
                                   hs
                                   (cons (cons "Cache-Control"
                                               "private, no-cache")
                                         hs)))
                           (hs (if (renew? s)
                                   (cons (login-cookie auth) hs)
                                   hs)))
                      (http-response-with-headers
                       resp (http-response-status resp) hs))))))))

    (define (has-header? headers name)
      (let loop ((hs headers))
        (and (pair? hs)
             (or (string-ci=? (car (car hs)) name) (loop (cdr hs))))))))
