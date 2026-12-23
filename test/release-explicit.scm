;;; Releasing the GObjects of collected wrappers, with the default
;;; policy: they wait until the application drains them.

(use-modules (gi) (gi types) (gi util)
             (oop goops)
             (ice-9 threads)
             (srfi srfi-1)
             (srfi srfi-64))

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
  (let ((pending (pending-gobject-release-count))
        (n (drain-gobject-releases))
        (disposed (take-disposed!)))
    (and (>= n 50)
         (>= n pending)
         (zero? (pending-gobject-release-count))
         (>= (length disposed) 50)
         (every (lambda (thread) (eq? thread (current-thread))) disposed))))

(test-equal "draining with nothing waiting releases nothing"
  0
  (drain-gobject-releases))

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
    (let ((pending (pending-gobject-release-count)))
      (and (null? (take-disposed!))
           (>= pending 100)
           (= pending (drain-gobject-releases))
           (= pending (length (take-disposed!)))))))

(test-error "the policy must be a known one"
  'wrong-type-arg
  (set-gobject-release-policy! 'sometime))

(test-equal "an unknown policy does not set it"
  'explicit
  (begin
    (set-gobject-release-policy! 'explicit)
    (gobject-release-policy)))

(test-error "the policy can be set only once, even to the same one"
  'misc-error
  (set-gobject-release-policy! 'explicit))

(test-error "or to another"
  'misc-error
  (set-gobject-release-policy! 'gc-thread))

(test-assert "a failed attempt changes nothing"
  (begin
    (false-if-exception (set-gobject-release-policy! 'main-context))
    (and (eq? (gobject-release-policy) 'explicit)
         (>= (drop-and-collect 100) 50)
         (null? (take-disposed!))
         (>= (drain-gobject-releases) 50))))

(test-end "release-explicit")
