(use-modules (gi) (gi util) (gi types)
             (oop goops)
             (system foreign)
             (srfi srfi-64))

(test-begin "pointer-object")

(use-typelibs ("GObject" "2.0") ("Gio" "2.0")
              (("GLib" "2.0") #:renamer (protect* '(test-equal test-assert test-skip format))))

;; Callbacks such as a GCompareDataFunc get untyped pointers.

(define (action-store . names)
  (let ((store (list-store:new (get-gtype <GSimpleAction>))))
    (for-each (lambda (name) (list-store:append store (simple-action:new name #f)))
              names)
    store))

(define (store-names store)
  (map (lambda (i) (action:get-name (list-model:get-item store i)))
       (iota (list-model:get-n-items store))))

(test-equal "sort a list store by its items"
  '("a" "b" "c")
  (let ((store (action-store "b" "c" "a")))
    (list-store:sort store
                     (lambda (x y data)
                       (let ((x (action:get-name (pointer->object x)))
                             (y (action:get-name (pointer->object y))))
                         (cond ((string<? x y) -1) ((string=? x y) 0) (else 1)))))
    (store-names store)))

(test-equal "find an item in a list store"
  '(#t 1)
  (let* ((store (action-store "a" "b" "c"))
         (wanted (list-model:get-item store 1)))
    (call-with-values
        (lambda ()
          (list-store:find-with-equal-func
           store wanted
           (lambda (x y)
             (string=? (action:get-name (pointer->object x))
                       (action:get-name (pointer->object y))))))
      list)))

(test-assert "an object of its own class"
  (let ((action (simple-action:new "a" #f)))
    (is-a? (pointer->object (slot-ref action 'value)) <GSimpleAction>)))

(test-assert "an object of a class it belongs to"
  (let ((action (simple-action:new "a" #f)))
    (is-a? (pointer->object (slot-ref action 'value) <GAction>) <GSimpleAction>)))

(test-error "an object of a class it doesn't belong to"
  'wrong-type-arg
  (let ((action (simple-action:new "a" #f)))
    (pointer->object (slot-ref action 'value) <GListStore>)))

(test-assert "the object holds a reference"
  (let* ((store (action-store "a"))
         (object #f))
    (list-store:find-with-equal-func
     store (list-model:get-item store 0)
     (lambda (x y) (set! object (pointer->object x)) #t))
    (list-store:remove-all store)
    (gc)
    (string=? "a" (action:get-name object))))

(test-equal "a copy of a boxed value"
  2000
  (let* ((date (date-time:new-utc 2000 1 1 0 0 0.0))
         (copy (pointer->object (slot-ref date 'value) <GDateTime>)))
    (date-time:get-year copy)))

(test-equal "#f for NULL"
  #f
  (pointer->object %null-pointer))

(test-error "a boxed value needs its class"
  'wrong-type-arg
  (let ((date (date-time:new-utc 2000 1 1 0 0 0.0)))
    (pointer->object (slot-ref date 'value) <GVariant>)))

;; test-error doesn't check the kind of error in every Guile.
(test-equal "a class that isn't of an instance or a boxed type"
  'wrong-type-arg
  (let ((date (date-time:new-utc 2000 1 1 0 0 0.0)))
    (catch #t
      (lambda () (pointer->object (slot-ref date 'value) <GIOErrorEnum>) 'no-error)
      (lambda (key . args) key))))

(test-end "pointer-object")
