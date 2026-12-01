;;; A GObject has one wrapper, which lives as long as anything holds
;;; the object.

(use-modules (gi) (gi types) (gi util)
             (oop goops)
             (ice-9 threads)
             (srfi srfi-64))

(test-begin "identity")

(use-typelibs ("GObject" "2.0") ("Gio" "2.0"))

(define (action-store . names)
  (let ((store (list-store:new (get-gtype <GSimpleAction>))))
    (for-each (lambda (name) (list-store:append store (simple-action:new name #f)))
              names)
    store))

(define (collect guardian)
  ;; Finalizers run in their own thread: try a few times.
  (let loop ((tries 0))
    (gc)
    (or (guardian)
        (and (< tries 50)
             (begin (usleep 20000) (loop (1+ tries)))))))

(test-assert "an object converted twice is eq?"
  (let ((store (action-store "a")))
    (eq? (list-model:get-item store 0) (list-model:get-item store 0))))

(test-assert "an object made in Scheme comes back eq?"
  (let ((store (list-store:new (get-gtype <GSimpleAction>)))
        (action (simple-action:new "a" #f)))
    (list-store:append store action)
    (eq? action (list-model:get-item store 0))))

(test-equal "a hashq table finds an object"
  'found
  (let ((store (action-store "a"))
        (table (make-hash-table)))
    (hashq-set! table (list-model:get-item store 0) 'found)
    (hashq-ref table (list-model:get-item store 0))))

(test-equal "an object property lasts while C holds the object"
  'state
  (let ((store (action-store "a"))
        (property (make-object-property)))
    (set! (property (list-model:get-item store 0)) 'state)
    ;; Nothing in Scheme holds the wrapper now.
    (gc) (gc)
    (property (list-model:get-item store 0))))

(test-assert "a wrapper is collected once C lets go of its object"
  (let ((store (action-store "a"))
        (guardian (make-guardian)))
    (guardian (list-model:get-item store 0))
    (list-store:remove-all store)
    (collect guardian)))

(test-assert "a wrapper is kept while C holds its object"
  (let ((store (action-store "a"))
        (guardian (make-guardian)))
    (guardian (list-model:get-item store 0))
    (gc) (gc)
    (not (guardian))))

(test-equal "a wrapper holds one reference"
  1
  (let ((object (make <GObject>)))
    (object:ref-count object)))

(test-equal "an array of objects as a vector or a list"
  '(2 4)
  (let ((store (list-store:new (get-gtype <GSimpleAction>))))
    (list-store:splice store 0 0 (vector (simple-action:new "a" #f)
                                         (simple-action:new "b" #f)))
    (let ((n (list-model:get-n-items store)))
      (list-store:splice store 0 0 (list (simple-action:new "c" #f)
                                         (simple-action:new "d" #f)))
      (list n (list-model:get-n-items store)))))

;; Making a wrapper runs GOOPS's initialize, which may raise.  The lock
;; on the wrappers was held then, and stayed held: other threads
;; converting objects waited for ever.
(define <IdentityRaiser> (register-type "IdentityRaiser" <GObject>))
(define-method (initialize (obj <IdentityRaiser>) initargs)
  (next-method)
  (error "initialize failed"))

(test-equal "an error making a wrapper doesn't block other threads"
  '(misc-error made)
  (let ((error-key (catch #t (lambda () (make <IdentityRaiser>) 'no-error)
                     (lambda (key . args) key)))
        (thread (call-with-new-thread (lambda () (make <GObject>) 'made))))
    (list error-key (join-thread thread (+ (current-time) 10) 'timed-out))))

(test-end "identity")
