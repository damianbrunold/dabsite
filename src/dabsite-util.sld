(define-library (dabsite util)
  (import (scheme base)
          (srfi 13)
          (scm database postgres)
          (scm net http request)
          (scm net http route)
          (scm uri)
          (dabsite db))
  (export alist-rows
          assoc-val
          exec
          non-empty-or-false
          non-empty-string?
          non-empty-trimmed?
          param-or
          public-web-url?
          row-field
          rows
          web-url?)
  (begin

    ;; ----------------------------------------------------------------
    ;; String predicates used across modules. A "non-empty string" is
    ;; a string that, after optional trimming, has at least one char.
    ;; The trimming variant is what most form-input checks want; the
    ;; plain one is for already-normalized values.
    ;; ----------------------------------------------------------------

    (define (non-empty-string? x) (and (string? x) (not (string=? x ""))))

    (define (non-empty-trimmed? x)
      (and (string? x) (not (string=? (string-trim-both x) ""))))

    (define (non-empty-or-false x) (and (non-empty-string? x) x))

    ;; ----------------------------------------------------------------
    ;; alist accessors. assoc-val returns #f when the key is missing;
    ;; row-field returns "" so HTML/format callers can splice it in
    ;; without a separate guard.
    ;; ----------------------------------------------------------------

    (define (assoc-val alist key)
      (let ((p (assoc key alist))) (and p (cdr p))))

    (define (row-field r k) (let ((p (assoc k r))) (if p (cdr p) "")))

    ;; ----------------------------------------------------------------
    ;; DB convenience wrappers. params (optional) is a list of values
    ;; for the $1, $2, ... placeholders in sql.
    ;; ----------------------------------------------------------------

    (define (query cfg sql maybe-params)
      (with-db cfg
        (lambda (c)
          (apply pg-query c sql (if (null? maybe-params)
                                    '()
                                    (car maybe-params))))))

    (define (rows cfg sql . maybe-params)
      (pg-result-rows (query cfg sql maybe-params)))

    (define (alist-rows cfg sql . maybe-params)
      (pg-result->alist-list (query cfg sql maybe-params)))

    (define (exec cfg sql . maybe-params)
      (with-db cfg
        (lambda (c)
          (apply pg-exec c sql (if (null? maybe-params)
                                   '()
                                   (car maybe-params))))))

    ;; A query parameter of req (decoded), or default when absent.
    (define (param-or req name default)
      (let ((p (assoc name (url-query-params (http-request-url req)))))
        (if (and p (string? (cdr p))) (cdr p) default)))

    ;; ----------------------------------------------------------------
    ;; URLs from outside (feeds, forms). web-url?: an absolute http(s)
    ;; URL with a host, so never javascript:, data: or a relative path.
    ;; public-web-url?: one that also does not name this machine or a
    ;; private network by address (the feed fetcher must not be pointed
    ;; at local services). Host names that resolve to such addresses are
    ;; not caught here.
    ;; ----------------------------------------------------------------

    (define (parsed-web-url s)
      (and (string? s)
           (let ((u (guard (e (#t #f)) (uri-parse (string-trim-both s)))))
             (and u
                  (member (uri-scheme u) '("http" "https"))
                  (uri-host u)
                  (not (string=? (uri-host u) ""))
                  u))))

    (define (web-url? s) (and (parsed-web-url s) #t))

    (define (local-host? host)
      (let ((h (string-downcase host)))
        (or (string=? h "localhost")
            (string-suffix? ".localhost" h)
            (string-suffix? ".local" h)
            (string-prefix? "127." h)
            (string-prefix? "10." h)
            (string-prefix? "192.168." h)
            (string-prefix? "169.254." h)
            (string-prefix? "0." h)
            (and (string-prefix? "172." h)
                 (let ((n (string->number
                           (substring h 4 (or (string-index h #\. 4)
                                              (string-length h))))))
                   (and n (>= n 16) (<= n 31))))
            ;; IPv6 (only addresses contain ":"): loopback, unspecified,
            ;; unique local, link local, IPv4-mapped
            (and (string-index h #\:)
                 (or (string=? h "::1")
                     (string=? h "::")
                     (string-prefix? "fc" h)
                     (string-prefix? "fd" h)
                     (string-prefix? "fe80:" h)
                     (string-prefix? "::ffff:" h))))))

    (define (public-web-url? s)
      (let ((u (parsed-web-url s)))
        (and u (not (local-host? (uri-host u))))))))
