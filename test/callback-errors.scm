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
          '("idle_add" "MainContext" "MainLoop" "timeout_add" "PRIORITY_DEFAULT"))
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
    (list (error-key (list-store:sort store (lambda (a b) (error "comparison failed"))))
          (length (names store)))))

(test-equal "C finishes what the callback was called for"
  (map number->string (iota 20))
  (let ((store (make-store 20)))
    (error-key (list-store:sort store (lambda (a b) (error "comparison failed"))))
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
  '(misc-error 1)
  (let* ((calls 0)
         (context (main-context:default)))
    (idle-add 0 (lambda () (set! calls (1+ calls)) (error "idle failed")))
    (list (error-key (main-context:iteration? context #f))
          ;; The source was removed, as for a callback that returned #f:
          ;; it doesn't run again.
          (begin
            (do ((i 0 (1+ i))) ((= i 5)) (main-context:iteration? context #f))
            calls))))

;; The report was written to the error port but left in its buffer, as
;; when the port is a file: a program whose main loop kept running never
;; showed it.
(test-assert "an error is reported before C returns"
  (let* ((file (tmpnam))
         (port (open-output-file file))
         (seen-sizes '()))
    (setvbuf port 'block)
    (with-error-to-port port
      (lambda ()
        (catch #t
          (lambda ()
            (list-store:sort (make-store 4)
                             (let ((first? #t))
                               (lambda (a b)
                                 (if first?
                                     (begin (set! first? #f) (error "comparison failed"))
                                     (set! seen-sizes (cons (stat:size (stat file)) seen-sizes)))
                                 0))))
          (lambda _ #f))))
    (close-port port)
    (delete-file file)
    ;; While the sort still ran, the report was already in the file.
    (and (pair? seen-sizes) (every positive? seen-sizes))))

(test-equal "an error in a signal handler"
  ;; It unwound through g_signal_emit, so later handlers didn't run.
  '(misc-error 1)
  (let ((action (simple-action:new "a" #f))
        (later 0))
    (connect action activate (lambda (a p) (error "handler failed")))
    (connect action activate (lambda (a p) (set! later (1+ later))))
    (list (error-key (action:activate action #f)) later)))

(test-equal "an error in a notify handler"
  '(misc-error 1 #f)
  (let ((action (simple-action:new "a" #f))
        (later 0))
    (connect action notify (lambda (a p) (error "notify failed")))
    (connect action notify (lambda (a p) (set! later (1+ later))))
    (list (error-key (set! (enabled action) #f)) later (action:get-enabled? action))))

(test-equal "an error in a signal accumulator"
  ;; It unwound through the emission too.
  '(misc-error 7)
  (let* ((failing (make-signal #:name "callback-errors-failing"
                               #:return-type G_TYPE_INT
                               #:accumulator (lambda (seed value) (error "accumulator failed"))))
         (working (make-signal #:name "callback-errors-working"
                               #:return-type G_TYPE_INT))
         (<Emitter> (register-type "CallbackErrorsEmitter" <GObject> #f
                                   (list failing working)))
         (emitter (make <Emitter>)))
    (connect emitter failing (lambda (self) 1))
    (connect emitter working (lambda (self) 7))
    (list (error-key (failing emitter))
          ;; GLib's emission state was left behind, so later emissions
          ;; (here, notify) could crash.
          (let ((action (simple-action:new "a" #f)))
            (connect action notify (lambda (a p) #t))
            (set! (enabled action) #f)
            (working emitter)))))

;;; Reports

(define (count-matches text substring)
  (let loop ((start 0) (n 0))
    (let ((i (string-contains text substring start)))
      (if i (loop (1+ i) (1+ n)) n))))

(test-equal "every error is reported, with a backtrace"
  ;; After the first, later errors went unreported until C returned.
  '(3 #t)
  (let* ((loop (main-loop:new #f #f))
         (report
          (with-error-to-string
           (lambda ()
             (timeout-add PRIORITY_DEFAULT 200 (lambda _ (main-loop:quit loop) #f))
             (for-each (lambda (i)
                         (timeout-add PRIORITY_DEFAULT (* i 10) (lambda _ (error "boom" i))))
                       '(1 2 3))
             (error-key (main-loop:run loop))))))
    (list (count-matches report "guile-gi: error in")
          (and (string-contains report "boom 3") (string-contains report "In ") #t))))

(test-equal "an error raised again and again is reported once, with a count"
  '(1 #t)
  (let* ((store (make-store 20))
         (report
          (with-error-to-string
           (lambda ()
             (error-key (list-store:sort store (lambda (a b) (error "comparison failed"))))))))
    (list (count-matches report "guile-gi: error in")
          (and (string-contains report "more times") #t))))

(test-end "callback-errors")
