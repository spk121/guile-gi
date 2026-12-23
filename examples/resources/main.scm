;;; As examples/builder, but the UI description is compiled into a
;;; GResource bundle, test.gresource, which is registered and read from.
;;; The build makes test.gresource from test.gresource.xml.

(use-modules (gi) (gi util))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

;; GTK and Gio each have an application:new; Gio's becomes %application:new.
(use-typelibs
 (("GObject" "2.0") #:select ())
 (("Gio" "2.0") #:renamer (protect* '(application:new)))
 ("Gtk" "4.0"))

(define (print-hello button)
  (display "Hello World")
  (newline))

(define (this-directory)
  (dirname (or (current-filename) (car (command-line)))))

(define (show-window app)
  (let* ((builder (builder:new-from-resource "/test/builder.ui"))
         (window (builder:get-object builder "window")))
    (window:set-application window app)
    (connect (builder:get-object builder "button1") clicked print-hello)
    (connect (builder:get-object builder "button2") clicked print-hello)
    (connect (builder:get-object builder "quit") clicked
             (lambda (button) (window:destroy window)))
    (window:present window)))

(define (main)
  (resources-register (resource:load (string-append (this-directory)
                                                    "/test.gresource")))
  (let ((app (application:new "org.guile-gi.Resources" '())))  ; no GApplicationFlags
    (connect app application:activate show-window)
    (exit (application:run app (command-line)))))

(main)
