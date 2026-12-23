(use-modules (gi) (gi repository))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

(require "Gio" "2.0")
(require "Gtk" "4.0")

(load-by-name "Gio" "Application") ;; activate, run
(load-by-name "Gtk" "Application")
(load-by-name "Gtk" "ApplicationWindow")
(load-by-name "Gtk" "Window") ;; present, destroy
(load-by-name "Gtk" "Button")

(define (print-hello widget)
  (display "Hello World\n"))

(define (activate-callback app)
  (let* ((window (make <GtkApplicationWindow>
                   #:application app
                   #:default-height 200
                   #:default-width 200
                   #:title "Window"))
         (button (make <GtkButton> #:label "Hello world")))
    (set-child window button)
    (connect button clicked print-hello)
    (connect button clicked (lambda _ (window:destroy window)))
    (present window)))

(define (main)
  (let ((app (make <GtkApplication> #:application-id "org.gtk.example")))
    (connect app activate activate-callback)
    (run app (command-line))))

(main)
