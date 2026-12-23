;;; GTK 4 and GSound: play a freedesktop event through PulseAudio.

(use-modules (gi) (ice-9 format))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

(use-typelibs
 (("GLib" "2.0") #:select (PRIORITY_DEFAULT idle-add timeout-add))
 (("Gio" "2.0") #:select (application:activate application:run
                          application:quit))
 (("Gtk" "4.0") #:select (application:new <GtkApplicationWindow>
                          <GtkButton> window:set-child window:present
                          clicked))
 (("GSound" "1.0") #:select (ATTR_EVENT_ID context:new context:play-full
                             context:play-full-finish?)))

(define smoke? (equal? (cdr (command-line)) '("--smoke-test")))

(unless (or smoke? (null? (cdr (command-line))))
  (format (current-error-port) "Usage: guile ~a [--smoke-test]~%"
          (car (command-line)))
  (exit 2))

;; Do not silently fall back to another libcanberra backend.
(setenv "CANBERRA_DRIVER" "pulse")

(define (main)
  (let ((app (application:new "org.guile-gi.SoundExample" '()))
        (status 1))
    (define (failed key . args)
      (format (current-error-port) "Sound playback failed: ~s ~s~%" key args)
      (when smoke? (application:quit app)))
    (define (play button)
      (catch #t
        (lambda ()
          (let ((context (context:new #f))
                (attributes (make-hash-table)))
            (hash-set! attributes ATTR_EVENT_ID "complete")
            (context:play-full
             context attributes #f
             (lambda (source result)
               (catch #t
                 (lambda ()
                   (if (context:play-full-finish? source result)
                       (when smoke?
                         (set! status 0)
                         (application:quit app))
                       (failed 'playback-failed '())))
                 failed)))))
        failed))
    (connect app application:activate
             (lambda (app)
               (catch #t
                 (lambda ()
                   (let ((window (make <GtkApplicationWindow>
                                   #:application app #:title "GTK 4 Sound"))
                         (button (make <GtkButton> #:label "Play sound")))
                     (window:set-child window button)
                     (connect button clicked play)
                     (window:present window)
                     (when smoke?
                       (timeout-add PRIORITY_DEFAULT 15000
                                    (lambda ()
                                      (failed 'timeout '())
                                      #f))
                       (idle-add PRIORITY_DEFAULT
                                 (lambda () (clicked button) #f)))))
                 failed)))
    (let ((result (application:run app (list (car (command-line))))))
      (exit (if smoke? (if (zero? result) status result) result)))))

(main)
