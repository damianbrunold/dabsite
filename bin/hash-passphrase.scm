;; Usage: scm bin/hash-passphrase.scm
;;        (asks for the passphrase twice, without echo; piped input works
;;        too: one line, or two that must match)
;; Emits: pbkdf2$<iterations>$<base64-salt>$<base64-hash>
;;
;; Paste the output into config.scm as auth-passphrase-hash.
;; The passphrase may also be given as the argument, but then it ends up
;; in the shell history and in the process list.

(import (scheme base)
        (scheme process-context)
        (scheme write)
        (scm crypto password)
        (scm terminal))

(define (ask prompt)
  (display prompt (current-error-port))
  (flush-output-port (current-error-port))
  (let ((s (read-password)))
    (newline (current-error-port))
    (if (eof-object? s) #f s)))

(define (read-passphrase)
  (let ((a (ask "Passphrase: ")))
    (cond ((or (not a) (string=? a ""))
           (display "no passphrase given\n" (current-error-port))
           (exit 2))
          (else
           (let ((b (ask "Again: ")))
             (cond ((and b (not (string=? a b)))
                    (display "the two entries differ\n" (current-error-port))
                    (exit 2))
                   (else a)))))))

(define (main args)
  (let ((pw (cond ((null? args) (read-passphrase))
                  ((null? (cdr args)) (car args))
                  (else
                   (display "usage: scm bin/hash-passphrase.scm [passphrase]\n"
                            (current-error-port))
                   (exit 2)))))
    (display (password-hash pw))
    (newline)))

(main (cdr (command-line)))
