;;; GHashTable arguments and return values.

(use-modules (gi) (gi types) (gi util)
             (ice-9 hash-table)
             (oop goops)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "ghashtable")

(use-typelibs (("Marshall" "1.0") #:renamer (protect* '(sizeof short int long size_t))))

(define-syntax-rule (values->list expr)
  (call-with-values (lambda () expr) list))

(test-equal "a NULL table is empty"
  ;; It used to be passed to GLib, which printed criticals.
  '(#f 0)
  (call-with-values (lambda () (ghashtable-utf8-none-out-uninitialized))
    (lambda (ok table) (list ok (hash-count (const #t) table)))))

(test-end "ghashtable")
