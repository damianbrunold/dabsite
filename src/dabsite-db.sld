(define-library (dabsite db)
  (import (scheme base)
          (rename (scm database migrations) (run-migrations! migrations-run!))
          (scm database postgres)
          (scm log))
  (export auth-generation
          bump-auth-generation!
          make-db-config
          run-migrations!
          with-db)
  (begin

    ;; A db-config carries the connection params plus an attached
    ;; connection pool. Features go through with-db / db-exec /
    ;; db-query and never touch the pool directly.

    ;; The database is reached through a connection pool; the config is
    ;; just that pool.
    (define-record-type db-config
      (%make-db-config-record pool)
      db-config?
      (pool db-config-pool))

    (define default-pool-capacity 8)

    (define (make-db-config host port user password database . opt)
      "Create a db-config and its backing connection pool. The optional
       argument is the pool capacity (default 8)."
      (let ((capacity (cond ((pair? opt) (car opt))
                            (else default-pool-capacity))))
        (%make-db-config-record (make-pg-pool host port user password
                                              database capacity))))

    (define (with-db cfg proc)
      (with-pg-pool-connection (db-config-pool cfg) proc))

    ;; --- Migrations ---
    ;;
    ;; Thin wrapper over (scm database migrations): opens a pg
    ;; connection and supplies the postgres-specific exec/query
    ;; callbacks. Each applied filename is logged via (scm log) so
    ;; lines end up in journald alongside everything else.

    (define (run-migrations! cfg dir)
      "Apply any pending SQL migrations from dir. Idempotent."
      (with-db cfg
        (lambda (conn)
          (log-info "migrate" (string-append "running migrations from " dir))
          (migrations-run! (lambda (sql) (pg-exec conn sql))
                           (lambda (sql) (pg-result-rows (pg-query conn sql)))
                           dir
                           `((log-proc ,(lambda (m)
                                          (log-info "migrate" m))))))))

    ;; --- the login generation (migration 0022, see (dabsite auth)) ---

    (define (auth-generation cfg)
      (with-db cfg
        (lambda (c)
          (let ((rows (pg-result-rows
                       (pg-query c
                                 "SELECT generation::text FROM auth_state WHERE id = 1"))))
            (if (pair? rows) (string->number (vector-ref (car rows) 0)) 0)))))

    (define (bump-auth-generation! cfg)
      (with-db cfg
        (lambda (c)
          (string->number
           (vector-ref (car (pg-result-rows
                             (pg-query c
                                       "UPDATE auth_state SET generation = generation + 1 WHERE id = 1 RETURNING generation::text")))
                       0)))))))
