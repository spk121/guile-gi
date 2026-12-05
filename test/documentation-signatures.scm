(use-modules (gi) (gi repository) (oop goops) (sxml simple) (sxml xpath)
             (srfi srfi-1) (srfi srfi-26) (srfi srfi-64) (ice-9 match)
             ((gi girepository) #:prefix gir:))

;; The documentation of each function's arguments and return values
;; (from %document) must match the procedure src/func actually builds:
;; its arities, including optional arguments, and its return values.

(define %document (@@ (gi documentation) %document))

;; Documented signatures, from %document's XML: one entry per
;; procedure, with the GI names of its container (or #f) and function.
(define (documented info)
  (let* ((xml (with-output-to-string (lambda () (%document info))))
         (tree (xml->sxml (string-append "<r xmlns:c=\"urn:c\">" xml "</r>")
                          #:namespaces '((c . "urn:c"))))
         (attr (lambda (node n) (let ((v ((sxpath `(@ ,n *text*)) node))) (and (pair? v) (car v)))))
         (entry (lambda (container fn)
                  (map (lambda (proc)
                         (list container (attr fn 'name)
                               (or (attr proc 'long-name) (attr proc 'name))
                               ((sxpath '(argument @ name *text*)) proc)
                               ((sxpath '(argument @ optional *text*)) proc)
                               ((sxpath '(return @ name *text*)) proc)))
                       ((sxpath '(scheme procedure)) fn)))))
    (append
     (append-map (cut entry #f <>) ((sxpath '(r function)) tree))
     (append-map (lambda (c)
                   ;; Constructors and static functions are <function>s.
                   (append-map (cut entry (attr c 'name) <>)
                               (append ((sxpath '(method)) c)
                                       ((sxpath '(function)) c))))
                 ((sxpath '(r *)) tree)))))

;; Real arities: methods whose gsubr carries the procedure's name.
(define (real-arities module name)
  (let ((g (module-ref module (string->symbol name) #f)))
    (if (is-a? g <generic>)
        (sort (delete-duplicates
               (filter-map (lambda (m)
                             (and (equal? (procedure-name (method-procedure m)) (string->symbol name))
                                  (length (method-specializers m))))
                           (generic-function-methods g)))
              <)
        '())))

;; Expected Scheme return values, rebuilt from the introspection data the way
;; the argument map does: the return value unless void or (skip), then each
;; out/inout argument that is not the length of a C array, leaving out
;; (skip) out arguments.
(define (expected-returns fn)
  (let* ((n (gir:callable-info-get-n-args fn))
         (args (map (cut gir:callable-info-get-arg fn <>) (iota n)))
         (ret (gir:callable-info-get-return-type fn))
         (len-index (lambda (ti)
                      (and (eq? (gir:type-info-get-tag ti) 'array)
                           (eq? (gir:type-info-get-array-type ti) 'c)
                           (let ((i (gir:type-info-get-array-length ti))) (and (>= i 0) i)))))
         (children (filter-map len-index (cons ret (map gir:arg-info-get-type args)))))
    (append
     (if (or (and (eq? (gir:type-info-get-tag ret) 'void) (not (gir:type-info-is-pointer? ret)))
             (gir:callable-info-skip-return? fn))
         '()
         '("%return"))
     (filter-map (lambda (a i)
                   (and (memq (gir:arg-info-get-direction a) '(out inout))
                        (not (memv i children))
                        (not (and (eq? (gir:arg-info-get-direction a) 'out)
                                  (gir:arg-info-is-skip? a)))
                        (gir:base-info-get-name a)))
                 args (iota n)))))

(define (mismatches ns ver)
  (gir:require ns #:version ver)
  (let ((module (typelib->module (list 'test 'documentation-signatures (string->symbol ns))
                                 ns ver))
        (found '()))
    (define (gir-function container fname)
      ;; Hand-written procedures, such as those of foreign structs, have
      ;; no introspection data, and names that aren't GI names.
      (false-if-exception (gir-function* container fname)))
    (define (gir-function* container fname)
      (if container
          (let ((c (gir:find-by-name ns container)))
            (and c (case (gir:base-info-get-type c)
                     ((object) (gir:object-info-find-method c fname))
                     ((struct) (gir:struct-info-find-method c fname))
                     ((union) (gir:union-info-find-method c fname))
                     ((interface) (gir:interface-info-find-method c fname))
                     (else #f))))
          (gir:find-by-name ns fname)))
    (define (dashes s) (string-map (lambda (c) (if (char=? c #\_) #\- c)) s))
    (define (check-one doc)
      (match doc
        ((container fname name args optional returns)
         (let ((arities (real-arities module name))
               (fn (gir-function container fname)))
           ;; Functions that aren't bound have nothing to compare.
           (unless (or (null? arities) (not fn))
             (let* ((n (length args))
                    (documented-arities (iota (1+ (length optional)) (- n (length optional)))))
               (unless (equal? arities documented-arities)
                 (set! found (cons (list name 'arities documented-arities 'real arities) found))))
             (let ((expected (map dashes (expected-returns fn)))
                   (documented (map dashes returns)))
               (unless (equal? expected documented)
                 (set! found (cons (list name 'returns documented 'expected expected) found)))))))))
    (for-each (lambda (info) (for-each check-one (documented info))) (infos ns))
    (reverse found)))

;; arg-info-get-closure only answers for callback arguments, but a
;; callback's own user data is marked as its own closure.
(define %arg-info-get-closure (@@ (gi girepository) %arg-info-get-closure))

;; Procedures that C calls: signal handlers, virtual function
;; overrides and procedures given for callbacks.  Their documented
;; arguments and returns must match how src/func/gig_callback.c calls
;; them: the instance, if any, then each argument that C passes in
;; (in, inout or caller-allocated out) and that isn't the length of a C
;; array, nor a callback's own user data; the return value unless it is
;; void, then each other output that isn't caller-allocated or a length.
(define (expected-call fn data-supplied?)
  (let* ((n (gir:callable-info-get-n-args fn))
         (args (map (cut gir:callable-info-get-arg fn <>) (iota n)))
         (ret (gir:callable-info-get-return-type fn))
         (len-index (lambda (ti)
                      (and (eq? (gir:type-info-get-tag ti) 'array)
                           (eq? (gir:type-info-get-array-type ti) 'c)
                           (let ((i (gir:type-info-get-array-length ti))) (and (>= i 0) i)))))
         (lengths (filter-map len-index (cons ret (map gir:arg-info-get-type args))))
         (callback? (eq? (gir:base-info-get-type fn) 'callback))
         (own-data
          (and callback?
               (or (list-index (lambda (a i) (eqv? (%arg-info-get-closure a) i))
                               args (iota n))
                   (and data-supplied? (> n 0)
                        (let ((ti (gir:arg-info-get-type (last args))))
                          (and (eq? (gir:type-info-get-tag ti) 'void)
                               (gir:type-info-is-pointer? ti)
                               (eq? (gir:arg-info-get-direction (last args)) 'in)
                               (- n 1)))))))
         (hidden? (lambda (i) (or (memv i lengths) (eqv? i own-data))))
         (names (lambda (keep?)
                  (filter-map (lambda (a i)
                                (and (not (hidden? i)) (keep? a)
                                     (gir:base-info-get-name a)))
                              args (iota n)))))
    (list
     (append (if (gir:callable-info-is-method? fn) '("self") '())
             (names (lambda (a)
                      (or (memq (gir:arg-info-get-direction a) '(in inout))
                          (gir:arg-info-is-caller-allocates? a)))))
     (append (if (and (eq? (gir:type-info-get-tag ret) 'void)
                      (not (gir:type-info-is-pointer? ret)))
                 '()
                 '("%return"))
             (names (lambda (a)
                      (and (memq (gir:arg-info-get-direction a) '(out inout))
                           (not (gir:arg-info-is-caller-allocates? a)))))))))

(define (call-mismatches ns ver)
  (gir:require ns #:version ver)
  (let ((found '()))
    (define (dashes s) (string-map (lambda (c) (if (char=? c #\_) #\- c)) s))
    (define (documented-call node)
      (let ((call ((sxpath '(scheme call)) node)))
        (and (pair? call)
             (list ((sxpath '(argument @ name *text*)) (car call))
                   ((sxpath '(return @ name *text*)) (car call))))))
    (define (check! what fn node data-supplied?)
      (let ((documented (documented-call node))
            (expected (map (cut map dashes <>) (expected-call fn data-supplied?))))
        (unless (equal? documented expected)
          (set! found (cons (list what 'documented documented 'expected expected) found)))))
    (for-each
     (lambda (info)
       ;; INFO is a (gi repository) info, for %document; the
       ;; introspection data is looked up by name in (gi girepository).
       (let* ((xml (with-output-to-string (lambda () (%document info))))
              (tree (xml->sxml (string-append "<r xmlns:c=\"urn:c\">" xml "</r>")
                               #:namespaces '((c . "urn:c"))))
              (attr (lambda (node n) (car ((sxpath `(@ ,n *text*)) node)))))
         (for-each
          (lambda (node)
            (check! (attr node 'name) (gir:find-by-name ns (attr node 'name)) node #t))
          ((sxpath '(r callback)) tree))
         (for-each
          (lambda (container)
            (let* ((gi (gir:find-by-name ns (attr container 'name)))
                   (object? (eq? (car container) 'class))
                   (find-signal (if object?
                                    gir:object-info-find-signal
                                    gir:interface-info-find-signal))
                   (find-vfunc (if object?
                                   gir:object-info-find-vfunc
                                   gir:interface-info-find-vfunc)))
              (for-each (lambda (node)
                          (let ((name (attr node 'name)))
                            (check! (list (attr container 'name) 'signal name)
                                    (find-signal gi name) node #f)))
                        ((sxpath '(signal)) container))
              (for-each (lambda (node)
                          (let ((name (attr node 'name)))
                            (check! (list (attr container 'name) 'vfunc name)
                                    (find-vfunc gi name) node #f)))
                        ((sxpath '(virtual-method)) container))))
          (append ((sxpath '(r class)) tree) ((sxpath '(r interface)) tree)))))
     (infos ns))
    (reverse found)))

(test-begin "documentation-signatures")

(test-equal "GLib" '() (mismatches "GLib" "2.0"))
(test-equal "GObject" '() (mismatches "GObject" "2.0"))

(if (false-if-exception (gir:require "Gio" #:version "2.0"))
    (test-equal "Gio" '() (mismatches "Gio" "2.0"))
    (begin
      (test-skip 1)
      (test-assert "Gio" #f)))

(if (false-if-exception (gir:require "Gtk" #:version "4.0"))
    (test-equal "Gtk" '() (mismatches "Gtk" "4.0"))
    (begin
      (test-skip 1)
      (test-assert "Gtk" #f)))

;; Signal handlers, overrides and callbacks.
(test-equal "GLib calls" '() (call-mismatches "GLib" "2.0"))
(test-equal "GObject calls" '() (call-mismatches "GObject" "2.0"))

(if (false-if-exception (gir:require "Gio" #:version "2.0"))
    (test-equal "Gio calls" '() (call-mismatches "Gio" "2.0"))
    (begin
      (test-skip 1)
      (test-assert "Gio calls" #f)))

(if (false-if-exception (gir:require "Gtk" #:version "4.0"))
    (test-equal "Gtk calls" '() (call-mismatches "Gtk" "4.0"))
    (begin
      (test-skip 1)
      (test-assert "Gtk calls" #f)))

(test-end "documentation-signatures")
