;;; Releasing the GObjects of collected wrappers in the thread that
;;; collects them.

(use-modules (gi) (gi types) (gi util)
             (oop goops)
             (ice-9 threads)
             (srfi srfi-1)
             (srfi srfi-64))

;; The key of the error that THUNK raises, or #f.
(define (error-key thunk)
  (catch #t (lambda () (thunk) #f) (lambda (key . args) key)))

(test-begin "release-gc-thread")

(use-typelibs ("GObject" "2.0"))

(define disposed-in '())
(define disposed-lock (make-mutex))
(define <Disposed>
  (register-type "ReleaseGCThreadDisposed" <GObject>
                 #:vfuncs `((dispose . ,(lambda (self)
                                          (with-mutex disposed-lock
                                            (set! disposed-in
                                                  (cons (current-thread) disposed-in)))
                                          (object:do-dispose <GObject> self))))))

(define (disposed-count)
  (with-mutex disposed-lock (length disposed-in)))

(define (take-disposed!)
  (with-mutex disposed-lock
    (let ((threads disposed-in))
      (set! disposed-in '())
      threads)))

;; Collects until PRED holds.  Finalizers run in their own thread.
(define (collect-until pred)
  (let loop ((tries 0))
    (gc)
    (or (pred)
        (and (< tries 50)
             (begin (usleep 20000) (loop (1+ tries)))))))

(define (make-some n)
  (map (lambda (i) (make <Disposed>)) (iota n)))

;; Made, and held, before the policy is set.
(define made-before (make-some 100))

(test-assert "before the policy is set, collected objects wait"
  (begin
    (make-some 100)
    (and (collect-until (lambda () (>= (pending-gobject-release-count) 50)))
         (zero? (disposed-count)))))

(test-assert "setting it releases those waiting, in the thread that sets it"
  (let ((pending (pending-gobject-release-count)))
    (set-gobject-release-policy! 'gc-thread)
    (let ((disposed (take-disposed!)))
      (and (eq? (gobject-release-policy) 'gc-thread)
           (zero? (pending-gobject-release-count))
           ;; The collector may release more meanwhile, in its thread.
           (>= (count (lambda (t) (eq? t (current-thread))) disposed) pending)))))

(test-assert "objects made before it was set are released when collected"
  (begin
    (set! made-before #f)
    (and (collect-until (lambda () (>= (disposed-count) 50)))
         (zero? (pending-gobject-release-count)))))

(test-assert "and so are objects made after"
  (begin
    (take-disposed!)
    (make-some 100)
    (and (collect-until (lambda () (>= (disposed-count) 50)))
         (zero? (pending-gobject-release-count)))))

(test-assert "they are released by the collector, not in a thread that waits"
  ;; Guile runs finalizers in a thread of its own, and in a thread that
  ;; calls gc: here, a worker, while this thread only waits for it.
  (begin
    (take-disposed!)
    (make-some 100)
    (join-thread
     (begin-thread
      (collect-until (lambda () (>= (disposed-count) 50)))))
    (let ((disposed (take-disposed!)))
      (and (>= (length disposed) 50)
           (not (memq (current-thread) disposed))))))

(test-equal "there is nothing to drain"
  0
  (drain-gobject-releases))

(test-eq "the policy can be set only once"
  'misc-error
  (error-key (lambda () (set-gobject-release-policy! 'explicit))))

(test-equal "and stays as it was"
  'gc-thread
  (gobject-release-policy))

(test-end "release-gc-thread")
