;;; Errors raised by Scheme code that C calls back.  They used to unwind
;;; through C, leaving it in the middle of whatever it was doing; they
;;; are now raised once C returns.

(use-modules (gi) (gi repository) (gi types)
             (oop goops)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "callback-errors")

(require "GLib" "2.0")
(require "Gio" "2.0")
(for-each (lambda (name) (load-by-name "Gio" name))
          '("ListStore" "ListModel" "SimpleAction" "Action"))
(for-each (lambda (name) (load-by-name "GLib" name))
          '("idle_add" "MainContext"))
(load-by-name "GObject" "Object")

(define (names store)
  (map (lambda (i) (action:get-name (list-model:get-item store i)))
       (iota (list-model:get-n-items store))))

(define (make-store n)
  (let ((store (list-store:new (get-gtype <GSimpleAction>))))
    (for-each (lambda (i) (list-store:append store (simple-action:new (number->string i) #f)))
              (iota n))
    store))

(define-syntax-rule (error-key expr)
  (catch #t (lambda () expr 'no-error) (lambda (key . args) key)))

(test-equal "an error in a callback is raised once C returns"
  ;; It unwound through g_list_store_sort, which lost 49 of the items.
  '(misc-error 50)
  (let ((store (make-store 50)))
    (list (error-key (list-store:sort store (lambda (a b data) (error "comparison failed"))))
          (length (names store)))))

(test-equal "C finishes what the callback was called for"
  (map number->string (iota 20))
  (let ((store (make-store 20)))
    (error-key (list-store:sort store (lambda (a b data) (error "comparison failed"))))
    (sort (names store) (lambda (a b) (< (string->number a) (string->number b))))))

(define <FailingModel>
  (register-type "CallbackErrorsModel" <GObject> '() '()
                 #:interfaces (list <GListModel>)
                 #:vfuncs `((get-item-type . ,(lambda (self) (get-gtype <GSimpleAction>)))
                            (get-n-items . ,(lambda (self) (error "no count")))
                            (get-item . ,(lambda (self i) #f)))))

(test-equal "an error in a virtual function override"
  '(misc-error misc-error)
  (let ((model (make <FailingModel>)))
    (list (error-key (list-model:get-n-items model))
          (error-key (list-model:get-n-items model)))))

(test-equal "an error in a main loop callback"
  '(misc-error #f 1)
  (let* ((calls 0)
         (context (main-context:default)))
    (idle-add 0 (lambda (data) (set! calls (1+ calls)) (error "idle failed")) #f #f)
    (list (error-key (main-context:iteration? context #f))
          ;; The source was removed, as for a callback that returned #f.
          (main-context:iteration? context #f)
          calls)))

(test-end "callback-errors")
