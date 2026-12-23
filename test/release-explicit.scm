;;; Releasing the GObjects of collected wrappers, with the default
;;; policy: they wait until the application drains them.

(use-modules (gi) (gi types) (gi util)
             (oop goops)
             (ice-9 threads)
             (srfi srfi-1)
             (srfi srfi-64))

;; The key of the error that THUNK raises, or #f.
(define (error-key thunk)
  (catch #t (lambda () (thunk) #f) (lambda (key . args) key)))

(test-begin "release-explicit")

(use-typelibs ("GObject" "2.0"))

;; Counts the disposals of the objects of a class, and in which thread
;; each ran.
(define disposed-in '())
(define disposed-lock (make-mutex))
(define <Disposed>
  (register-type "ReleaseExplicitDisposed" <GObject>
                 #:vfuncs `((dispose . ,(lambda (self)
                                          (with-mutex disposed-lock
                                            (set! disposed-in
                                                  (cons (current-thread) disposed-in)))
                                          (object:do-dispose <GObject> self))))))

(define (take-disposed!)
  (with-mutex disposed-lock
    (let ((threads disposed-in))
      (set! disposed-in '())
      threads)))

;; Collects until the finalizers seem to have queued all they will.
(define (settle)
  (let loop ((last -1) (same 0))
    (gc)
    (usleep 20000)
    (let ((n (pending-gobject-release-count)))
      (unless (>= same 5)
        (loop n (if (= n last) (1+ same) 0))))))

;; Drops N objects, and collects until at least half of them wait to be
;; released.  Finalizers run in their own thread, and the collector is
;; conservative, so it tries a few times, and some may survive.
(define (drop-and-collect n)
  (do ((i 0 (1+ i))) ((= i n))
    (make <Disposed>))
  (let loop ((tries 0))
    (gc)
    (unless (or (>= (pending-gobject-release-count) (quotient n 2)) (= tries 50))
      (usleep 20000)
      (loop (1+ tries))))
  (pending-gobject-release-count))

(test-equal "the default policy is explicit"
  'explicit
  (gobject-release-policy))

(test-assert "collected objects wait to be drained"
  (begin
    (drain-gobject-releases)
    (take-disposed!)
    (and (>= (drop-and-collect 100) 50)
         (begin (usleep 100000) (null? (take-disposed!))))))

(test-assert "draining releases them in the thread that drains"
  ;; The finalizer thread may queue more meanwhile.
  (let* ((pending (pending-gobject-release-count))
         (n (drain-gobject-releases))
         (disposed (take-disposed!)))
    (and (>= n pending 50)
         (= n (length disposed))
         (every (lambda (thread) (eq? thread (current-thread))) disposed))))

(test-equal "draining twice releases nothing the second time"
  0
  (begin
    (settle)
    (drain-gobject-releases)
    (let ((n (drain-gobject-releases)))
      (take-disposed!)
      n)))

(test-assert "another thread can drain them"
  (begin
    (drop-and-collect 100)
    (let* ((thread #f)
           (n (join-thread
               (begin-thread
                (set! thread (current-thread))
                (drain-gobject-releases))))
           (disposed (take-disposed!)))
      (and (>= n 50)
           (every (lambda (t) (eq? t thread)) disposed)))))

(test-assert "objects collected by several threads all wait"
  (begin
    (drain-gobject-releases)
    (take-disposed!)
    (for-each join-thread
              (map (lambda (i)
                     (begin-thread
                      (do ((j 0 (1+ j))) ((= j 50))
                        (make <Disposed>))
                      (gc)))
                   (iota 4)))
    (let loop ((tries 0))
      (gc)
      (unless (or (>= (pending-gobject-release-count) 100) (= tries 50))
        (usleep 20000)
        (loop (1+ tries))))
    (let* ((pending (pending-gobject-release-count))
           (none-yet (null? (take-disposed!)))
           (n (drain-gobject-releases)))
      (and none-yet
           (>= n pending 100)
           (= n (length (take-disposed!)))))))

(test-eq "the policy must be a known one"
  'wrong-type-arg
  (error-key (lambda () (set-gobject-release-policy! 'sometime))))

(test-equal "an unknown policy does not set it"
  'explicit
  (begin
    (set-gobject-release-policy! 'explicit)
    (gobject-release-policy)))

(test-eq "the policy can be set only once, even to the same one"
  'misc-error
  (error-key (lambda () (set-gobject-release-policy! 'explicit))))

(test-eq "or to another"
  'misc-error
  (error-key (lambda () (set-gobject-release-policy! 'gc-thread))))

(test-eq "or to one that isn't a policy"
  'misc-error
  (error-key (lambda () (set-gobject-release-policy! 'sometime))))

(test-assert "a failed attempt changes nothing"
  (begin
    (false-if-exception (set-gobject-release-policy! 'main-context))
    (and (eq? (gobject-release-policy) 'explicit)
         (>= (drop-and-collect 100) 50)
         (null? (take-disposed!))
         (>= (drain-gobject-releases) 50))))

;; A dispose override that raises an error, once.
(define raise-in-dispose? #t)
(define raising-disposed 0)
(define <Raising>
  (register-type "ReleaseExplicitRaising" <GObject>
                 #:vfuncs `((dispose . ,(lambda (self)
                                          (object:do-dispose <GObject> self)
                                          (set! raising-disposed (1+ raising-disposed))
                                          (when raise-in-dispose?
                                            (set! raise-in-dispose? #f)
                                            (throw 'raised-in-dispose)))))))

(test-assert "an error in a dispose override is raised by the drain"
  (begin
    (settle)
    (drain-gobject-releases)
    (do ((i 0 (1+ i))) ((= i 100))
      (make <Raising>))
    (let loop ((tries 0))
      (gc)
      (unless (or (>= (pending-gobject-release-count) 50) (= tries 50))
        (usleep 20000)
        (loop (1+ tries))))
    (let* ((pending (pending-gobject-release-count))
           (raised (catch 'raised-in-dispose
                     (lambda () (drain-gobject-releases) #f)
                     (lambda _ #t))))
      ;; Those queued were all released, despite the error; the queue
      ;; may hold others too.
      (and (>= pending 50)
           raised
           (>= raising-disposed 50)))))

(test-end "release-explicit")
