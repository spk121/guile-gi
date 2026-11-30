;;; GHashTable arguments and return values.

(use-modules (gi) (gi types) (gi util)
             (ice-9 hash-table)
             (oop goops)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "ghashtable")

(use-typelibs (("Marshall" "1.0") #:renamer (protect* '(sizeof short int long size_t)))
              ("Extra" "1.0")
              ("GObject" "2.0"))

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

(define (table . entries)
  (let ((h (make-hash-table)))
    (for-each (lambda (e) (hash-set! h (car e) (cdr e))) entries)
    h))

(test-assert "unsigned keys and values to C"
  ;; They used to be packed as signed integers, so keys didn't match
  ;; and small values came out negative.
  (ghashtable-uint-in? (table '(1 . 3000000000) '(3000000000 . 2))))

(test-assert "small integer keys and values to C"
  (ghashtable-small-ints-in? (table '(-5 . 200) '(100 . 7))))

(test-assert "boolean values to C"
  ;; Booleans, enums and flags were rejected as unsupported.
  (ghashtable-boolean-in? (table '("yes" . #t) '("no" . #f))))

(test-assert "enum keys and flags values to C"
  (ghashtable-enum-flags-in?
   (table (cons (symbol->color 'blue) "sky"))
   (table (cons "loud" (list->style '(bold underline))))))

(test-assert "64-bit unsigned keys to C"
  ;; They used to be treated as pointers.
  (ghashtable-uint64-keys-in? (table (cons (expt 2 40) "big"))))

(test-assert "float keys to C"
  ;; They were hashed and compared as doubles, which reads past them.
  (ghashtable-float-keys-in? (table '(1.5 . "one and a half") '(-2.25 . "minus"))))

(test-assert "object values from C"
  ;; Element types such as GObject aren't pointer types in the typelib,
  ;; so they were left unconverted, and rejected going to C.
  (let ((h (ghashtable-object-return)))
    (is-a? (hash-ref h "obj") <GObject>)))

(test-equal "object values to C"
  1
  (ghashtable-object-none-in (table (cons "x" (make <GObject>)))))

(test-equal "objects in a table given to C"
  ;; The table took a reference to each object that nothing released.
  '(1 1)
  (let ((obj (make <GObject>)))
    (list (ghashtable-object-full-in (table (cons "x" obj)))
          (object:ref-count obj))))

(test-equal "tables lent to C are freed"
  ;; A table passed with transfer none was never freed.
  '(1 1)
  (let ((obj (make <GObject>)))
    (list (ghashtable-object-none-in (table (cons "x" obj)))
          (object:ref-count obj))))

(define (strings)
  (table '("-1" . "1") '("0" . "0") '("1" . "-1") '("2" . "-2")))

(define expected-strings
  '(("-1" . "1") ("0" . "0") ("1" . "-1") ("2" . "-2")))

(test-equal "outputs with each transfer"
  (list expected-strings expected-strings expected-strings)
  (map contents (list (ghashtable-utf8-none-out)
                      (ghashtable-utf8-container-out)
                      (ghashtable-utf8-full-out))))

(test-equal "return values with each transfer"
  (list expected-strings expected-strings expected-strings)
  (map contents (list (ghashtable-utf8-none-return)
                      (ghashtable-utf8-container-return)
                      (ghashtable-utf8-full-return))))

(test-equal "inout arguments with each transfer"
  (make-list 3 '(("-1" . "1") ("0" . "0") ("1" . "1")))
  (map contents (list (ghashtable-utf8-none-inout! (strings))
                      (ghashtable-utf8-container-inout! (strings))
                      (ghashtable-utf8-full-inout! (strings)))))

(test-equal "inout arguments leave the Scheme table alone"
  expected-strings
  (let ((h (strings)))
    (ghashtable-utf8-full-inout! h)
    (contents h)))

(test-assert "repeated calls with each transfer"
  (begin
    (do ((i 0 (1+ i))) ((= i 500))
      (ghashtable-utf8-full-out)
      (ghashtable-utf8-container-return)
      (ghashtable-utf8-none-inout! (strings))
      (ghashtable-utf8-container-inout! (strings))
      (ghashtable-utf8-full-inout! (strings))
      (ghashtable-utf8-none-in (strings)))
    (gc)
    #t))

;;; Boxed values

(test-equal "boxed values in tables lent to C are copied and freed"
  '(1 0)
  (let* ((c (counted:new 1))
         (before (counted-live))
         (n (ghashtable-counted-none-in (table (cons "x" c)))))
    (list n (- (counted-live) before))))

(test-equal "boxed values in a table with transfer container are freed"
  '(1 0)
  (let* ((c (counted:new 1))
         (before (counted-live))
         (n (ghashtable-counted-container-in (table (cons "x" c)))))
    (list n (- (counted-live) before))))

(test-equal "boxed values in a table given to C are freed by C"
  '(2 0)
  (let* ((a (counted:new 1))
         (b (counted:new 2))
         (before (counted-live))
         (n (ghashtable-counted-full-in (table (cons "a" a) (cons "b" b)))))
    (list n (- (counted-live) before))))

(test-equal "boxed values in a table C keeps outlive their Scheme objects"
  '(9 9)
  (begin
    (ghashtable-counted-keep (table (cons "x" (counted:new 9))))
    (gc) (gc)
    (let ((value (ghashtable-counted-kept-value "x")))
      (ghashtable-counted-keep (table (cons "y" (counted:new 9))))
      (list value (ghashtable-counted-kept-value "y")))))

((@ (gi repository) load-by-name) "GLib" "Variant")

(test-equal "variants in a table C keeps outlive their Scheme objects"
  '(42 43)
  (let ((keep (lambda (n)
                (ghashtable-variant-keep (table (cons "x" (variant:new-int32 n))))
                (gc) (gc)
                ;; Reuse the memory of anything that was freed.
                (for-each (lambda (i) (variant:new-int32 -1)) (iota 1000))
                (ghashtable-variant-kept-value "x"))))
    (list (keep 42) (keep 43))))

(test-equal "a variant given to C is still usable"
  '(5 5 5)
  (let* ((v (variant:new-int32 5))
         (n (variant-full-in v)))
    (gc)
    (for-each (lambda (i) (variant:new-int32 -1)) (iota 1000))
    (list n (variant:get-int32 v) (variant-full-in v))))

(define (boxed-table-from-c proc)
  ;; The value, and how many more ExtraCounted exist, after PROC.
  (gc)
  (let* ((before (counted-live))
         (table (proc))
         (value (hash-ref table "x"))
         (more (- (counted-live) before)))
    (gc)
    (list (counted:value value) more)))

(test-equal "boxed values in a table C lends are copied"
  ;; C's own value and Scheme's copy.
  '(1 2)
  (boxed-table-from-c ghashtable-counted-none-return))

(test-equal "boxed values in a table with transfer container are copied"
  '(2 2)
  (boxed-table-from-c ghashtable-counted-container-return))

(test-equal "boxed values in a table C gives are copied, and the table freed"
  '(3 1)
  (boxed-table-from-c ghashtable-counted-full-return))

(test-end "ghashtable")
