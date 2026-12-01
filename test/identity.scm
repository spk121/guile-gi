;;; A GObject has one wrapper, which lives as long as anything holds
;;; the object.

(use-modules (gi) (gi types) (gi util)
             (oop goops)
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

(test-end "identity")
