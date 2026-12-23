;;; Releasing the GObjects of collected wrappers in an idle source of
;;; the default main context.

(use-modules (gi) (gi types) (gi repository) (gi util)
             (oop goops)
             (ice-9 threads)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "release-main-context")

(require "GLib" "2.0")
(load-by-name "GLib" "MainLoop")
(load-by-name "GLib" "MainContext")
(load-by-name "GLib" "PRIORITY_DEFAULT")
(load-by-name "GLib" "timeout_add")
(require "GObject" "2.0")
(load-by-name "GObject" "Object")

(define main (current-thread))
(define on-main 0)
(define elsewhere 0)
(define counts-lock (make-mutex))
(define <Disposed>
  (register-type "ReleaseMainContextDisposed" <GObject>
                 #:vfuncs `((dispose . ,(lambda (self)
                                          (with-mutex counts-lock
                                            (if (eq? (current-thread) main)
                                                (set! on-main (1+ on-main))
                                                (set! elsewhere (1+ elsewhere))))
                                          (object:do-dispose <GObject> self))))))

(define (reset-counts!)
  (with-mutex counts-lock (set! on-main 0) (set! elsewhere 0)))

(define (collect-until pred)
  (let loop ((tries 0))
    (gc)
    (or (pred)
        (and (< tries 50)
             (begin (usleep 20000) (loop (1+ tries)))))))

(define (make-some n)
  (map (lambda (i) (make <Disposed>)) (iota n)))

(define (iterate-default-context)
  (let ((context (main-context:default)))
    (do ((i 0 (1+ i)))
        ((or (= i 1000) (not (main-context:iteration? context #f)))))))

;; Made, and held, before the policy is set.
(define made-before (make-some 100))

(test-assert "before the policy is set, collected objects wait"
  (begin
    (make-some 100)
    (collect-until (lambda () (>= (pending-gobject-release-count) 50)))))

(test-assert "setting it leaves them for the main context"
  (let ((pending (pending-gobject-release-count)))
    (set-gobject-release-policy! 'main-context)
    (and (eq? (gobject-release-policy) 'main-context)
         (>= (pending-gobject-release-count) pending)
         (zero? on-main))))

(test-assert "which releases them in its own thread"
  (begin
    (iterate-default-context)
    (and (zero? (pending-gobject-release-count))
         (>= on-main 50)
         (zero? elsewhere))))

(test-assert "without a main loop, objects collected later wait"
  (begin
    (reset-counts!)
    (set! made-before #f)
    (and (collect-until (lambda () (>= (pending-gobject-release-count) 50)))
         (zero? on-main)
         (zero? elsewhere))))

(test-assert "objects made before the policy was set are released by the main context"
  (begin
    (iterate-default-context)
    (and (zero? (pending-gobject-release-count))
         (>= on-main 50)
         (zero? elsewhere))))

(test-assert "objects made after it are disposed of in the thread running the main loop"
  ;; The collector releases them in a thread of its own.
  (let ((loop (main-loop:new #f #f))
        (ticks 0))
    (reset-counts!)
    (timeout-add PRIORITY_DEFAULT 20
                 (lambda _
                   (set! ticks (1+ ticks))
                   ;; Made, and collected, while the loop runs.
                   (when (= ticks 1)
                     (make-some 100))
                   (when (< ticks 10) (gc))
                   (or (< ticks 60) (begin (main-loop:quit loop) #f))))
    (main-loop:run loop)
    (and (> on-main 50) (= elsewhere 0))))

(test-error "the policy can be set only once"
  'misc-error
  (set-gobject-release-policy! 'gc-thread))

(test-equal "and stays as it was"
  'main-context
  (gobject-release-policy))

(test-end "release-main-context")
