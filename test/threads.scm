;;; Calls, callbacks and signal handlers in several Guile threads at
;;; once, and the process exiting while the collector releases objects.

(use-modules (gi) (gi repository) (gi types) (gi util)
             (ice-9 threads)
             (oop goops)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "threads")

(require "Gio" "2.0")
(for-each (lambda (name) (load-by-name "Gio" name))
          '("File" "ListStore" "ListModel" "SimpleAction" "Action"))
(require "GObject" "2.0")
(load-by-name "GObject" "Object")

;; Guile's module system looks up a variable the first time it is used,
;; which isn't safe in several threads at once: use these here first.
(define (made-instance-of? class)
  (eq? (class-of (make class)) class))
(made-instance-of? (register-type (format #f "ThreadsType~a" 'main) <GObject>))

(test-assert "types defined in eight threads at once"
  (let ((results
         (map join-thread
              (map (lambda (i)
                     (call-with-new-thread
                      (lambda ()
                        (map (lambda (j)
                               (made-instance-of?
                                (register-type (format #f "ThreadsType~a_~a" i j) <GObject>)))
                             (iota 50)))))
                   (iota 8)))))
    (every (lambda (r) (every identity r)) results)))

(define (work i)
  (let ((store (list-store:new (get-gtype <GSimpleAction>)))
        (activations 0))
    (do ((j 0 (1+ j))) ((= j 200))
      (let ((action (simple-action:new (format #f "action-~a-~a" i j) #f)))
        (connect action activate (lambda (a p) (set! activations (1+ activations))))
        (list-store:append store action)
        (action:activate action #f)
        (file:get-basename (file:new-for-path (format #f "/tmp/file-~a" j)))))
    (list-store:sort store (lambda (a b data) 0) #f)
    (list (list-model:get-n-items store) activations)))

(work 'main)

(test-equal "calls, callbacks and signal handlers in eight threads"
  (make-list 8 '(200 200))
  (map join-thread
       (map (lambda (i) (call-with-new-thread (lambda () (work i)))) (iota 8))))

(gc)

(test-end "threads")
