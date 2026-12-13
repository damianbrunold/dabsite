;; Unit tests for (dabsite files) — pure helpers only.

(import (scheme base)
        (scm module))
(module-search-path! (cons "src" (module-search-path)))

(import (scm test)
        (dabsite files))

(test-runner-factory scm-test-runner)
(test-begin "files")

(test-group "served-type"
  ;; shown in the browser
  (test-equal "image/png" (served-type "icon.png"))
  (test-equal "image/jpeg" (served-type "PHOTO.JPG"))
  (test-equal "application/pdf" (served-type "doc.pdf"))
  (test-equal "text/plain; charset=utf-8" (served-type "notes.txt"))
  ;; never shown: could run script on the site's origin
  (test-eqv #f (served-type "x.svg"))
  (test-eqv #f (served-type "x.html"))
  (test-eqv #f (served-type "x.js"))
  (test-eqv #f (served-type "x.xml"))
  (test-eqv #f (served-type "weird")))

(test-group "safe-public-name"
  (test-equal "x.png" (safe-public-name "x.png"))
  (test-equal "photo.jpg" (safe-public-name "/tmp/photo.jpg"))
  (test-equal "photo.jpg" (safe-public-name "C:\\users\\x\\photo.jpg"))
  (test-eqv #f (safe-public-name ""))
  (test-eqv #f (safe-public-name #f))
  (test-eqv #f (safe-public-name "../etc/passwd"))
  (test-eqv #f (safe-public-name ".hidden"))
  (test-eqv #f (safe-public-name "/foo/../bar"))
  ;; control bytes + quotes must be rejected
  (test-eqv #f (safe-public-name "x\ry.png"))
  (test-eqv #f (safe-public-name "x\ny.png"))
  (test-eqv #f (safe-public-name (string #\a (integer->char 0) #\b)))
  (test-eqv #f (safe-public-name "x\"y.png")))

(test-end "files")
