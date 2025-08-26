(define-module (maak)
  #:declarative? #t
  #:use-module (maak maak))

;; ====== Maak constants ======

(define lang-var
  "LANG=C.UTF-8")

(define stack-cmd
  "stack --nix")

;; ====== Maak tasks ======

(define (test)
  ($ (list lang-var stack-cmd "test")))

(define (build)
  ($ (list lang-var stack-cmd "build")))

(define (release)
  ($ (list lang-var stack-cmd "sdist .")))
