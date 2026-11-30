(use-modules (gi) (gi types) (gi repository) (gi util)
             (ice-9 threads)
             (ice-9 textual-ports)
             (srfi srfi-1)
             (srfi srfi-64))

(define mingw?
  (string-contains %host-type "-mingw32"))

(require "GLib" "2.0")
(load-by-name "GLib" "IOCondition")
(load-by-name "GLib" "MainLoop")
(load-by-name "GLib" "MainContext")
(load-by-name "GLib" "PRIORITY_DEFAULT")
(load-by-name "GLib" "idle_add")
(load-by-name "GLib" "timeout_add")
(require "GObject" "2.0")
(load-by-name "GObject" "Object")

;; g_unix_fd_add_full is GLibUnix.fd_add_full since GLib 2.80, and
;; GLib 2.88 dropped the old GLib.unix_fd_add_full name.  GLibUnix
;; doesn't exist before 2.80, so fall back to the old name there.
(define unix-fd-add-full
  (cond
   (mingw? #f)
   ((false-if-exception (begin (require "GLibUnix" "2.0") #t))
    (load-by-name "GLibUnix" "fd_add_full")
    (module-ref (current-module) 'fd-add-full))
   (else
    (load-by-name "GLib" "unix_fd_add_full")
    (module-ref (current-module) 'unix-fd-add-full))))

(define loop #f)

(test-begin "main-loop")

(test-assert "new MainLoop"
  (begin
    (set! loop (main-loop:new #f #t))
    (is-a? loop <GMainLoop>)))

(test-assert "is running" (is-running? loop))
(test-assert "get context" (is-a? (get-context loop) <GMainContext>))

(define %idle-counter 0)

(define on-idle-quit
  (let ((%idle-quit-counter 0))
    (lambda _
      (set! %idle-quit-counter (1+ %idle-quit-counter))
      (when (= %idle-counter %idle-quit-counter)
        (quit loop))
      #f)))

(define n-idle 0)
(define n-timeout 0)

(test-assert "add idle"
  (idle-add PRIORITY_DEFAULT
            (lambda _
              (if (= n-idle 5)
                  #f
                  (begin (set! n-idle (1+ n-idle)) #t)))
            #f
            on-idle-quit))

(if (test-passed?)
    (set! %idle-counter (1+ %idle-counter))
    (test-expect-fail "idle ran 5 times"))

(test-assert "add timeout"
  (timeout-add PRIORITY_DEFAULT
               100
               (lambda _
                 (if (= n-timeout 5)
                     #f
                     (begin (set! n-timeout (1+ n-timeout)) #t)))
               #f
               on-idle-quit))

(if (test-passed?)
    (set! %idle-counter (1+ %idle-counter))
    (test-expect-fail "timeout ran 5 times"))

(define unix-fd-sample-text "Lorem ipsum dolor sit amet")
(define unix-fd-result #f)

;; No unix fd's in MinGW
(when  mingw?
  (test-skip 5))

(test-assert "add unix-fd callback"
  (< 0
     (let* ((ports (pipe))
            (in-port (car ports))
            (out-port (cdr ports)))
       (display unix-fd-sample-text out-port)
       (newline out-port)
       (close out-port)
       (unix-fd-add-full PRIORITY_DEFAULT
                         (port->fdes in-port)
                         (list->iocondition '(hup in))
                         (lambda (fd condition dummy)
                           (cond
                            ((flags-set? condition 'in)
                             (let* ((port (dup->inport fd))
                                    (line (get-line port)))
                               (set! unix-fd-result line)
                               #t))
                            ((flags-set? condition 'hup)
                             ;; close in-port on SIGHUP
                             (close in-port)
                             #f)))
                         #f
                         (const #f)))))

(test-assert "run mainloop"
  (begin
    (run loop)
    #t))

(test-equal "idle ran 5 times" 5 n-idle)
(test-equal "timeout ran 5 times" 5 n-timeout)

(test-equal "unix-fd callback ran"
  unix-fd-sample-text
  unix-fd-result)

(test-equal "an idle callback is freed when its source is removed"
  '(#t 3 #f)
  (let* ((n 0)
         (proc (lambda _ (set! n (1+ n)) (< n 3)))
         (context (main-context:default)))
    (idle-add PRIORITY_DEFAULT proc #f #f)
    (let ((before (is-registered-callback? proc)))
      (do ((i 0 (1+ i)))
          ((or (= i 100) (not (main-context:iteration? context #f)))))
      (list before n (is-registered-callback? proc)))))

(test-assert "objects are disposed of in the thread running the main loop"
  ;; The collector releases them in a thread of its own.
  (let* ((main (current-thread))
         (on-main 0)
         (elsewhere 0)
         (<Disposed>
          (register-type "MainLoopDisposed" <GObject>
                         #:vfuncs `((dispose . ,(lambda (self)
                                                  (if (eq? (current-thread) main)
                                                      (set! on-main (1+ on-main))
                                                      (set! elsewhere (1+ elsewhere)))
                                                  (object:do-dispose <GObject> self))))))
         (loop (main-loop:new #f #f))
         (ticks 0))
    (timeout-add PRIORITY_DEFAULT 20
                 (lambda _
                   (set! ticks (1+ ticks))
                   ;; Made, and collected, while the loop runs.
                   (when (= ticks 1)
                     (do ((i 0 (1+ i))) ((= i 100))
                       (make <Disposed>)))
                   (when (< ticks 10) (gc))
                   (or (< ticks 60) (begin (main-loop:quit loop) #f)))
                 #f #f)
    (main-loop:run loop)
    (and (> on-main 50) (= elsewhere 0))))

(test-end "main-loop")
