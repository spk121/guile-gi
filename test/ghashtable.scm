;;; GHashTable arguments and return values.

(use-modules (gi) (gi types) (gi util)
             (ice-9 hash-table)
             (oop goops)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "ghashtable")

(use-typelibs (("Marshall" "1.0") #:renamer (protect* '(sizeof short int long size_t)))
              ("Extra" "1.0"))

(define (contents table)
  ;; TABLE's entries, sorted, with enums and flags as symbols.
  (define (plain x)
    ;; Marshall's module has its own enum->symbol and flags->list.
    (cond ((is-a? x <GEnum>) ((@ (gi types) enum->symbol) x))
          ((is-a? x <GFlags>)
           (sort ((@ (gi types) flags->list) x)
                 (lambda (a b) (string<? (symbol->string a) (symbol->string b)))))
          (else x)))
  (sort (hash-map->list (lambda (k v) (cons (plain k) (plain v))) table)
        (lambda (a b) (string<? (object->string a) (object->string b)))))

(define-syntax-rule (values->list expr)
  (call-with-values (lambda () expr) list))

(test-equal "a NULL table is empty"
  ;; It used to be passed to GLib, which printed criticals.
  '(#f 0)
  (call-with-values (lambda () (ghashtable-utf8-none-out-uninitialized))
    (lambda (ok table) (list ok (hash-count (const #t) table)))))

(test-equal "unsigned keys and values stored in pointers"
  ;; Unsigned integers used to be read as pointers to 64-bit integers.
  '((1 . 3000000000) (3000000000 . 2))
  (contents (ghashtable-uint-return)))

(test-equal "small integer keys and values stored in pointers"
  '((-5 . 65535) (100 . 7))
  (contents (ghashtable-small-ints-return)))

(test-equal "boolean values"
  ;; Booleans, unichars, enums and flags weren't converted at all.
  '(("no" . #f) ("yes" . #t))
  (contents (ghashtable-boolean-return)))

(test-equal "unichar keys"
  '((#\a . "a") (#\x2665 . "heart"))
  (contents (ghashtable-unichar-return)))

(test-equal "enum values"
  '(("grass" . green) ("sky" . blue))
  (contents (ghashtable-enum-return)))

(test-equal "flags values"
  '(("loud" . (bold underline)) ("plain" . ()))
  (contents (ghashtable-flags-return)))

(test-end "ghashtable")
