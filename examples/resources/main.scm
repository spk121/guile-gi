;;; As examples/builder, but the UI description is compiled into a
;;; GResource bundle, test.gresource, which is registered and read from.
;;; The build makes test.gresource from test.gresource.xml.

(use-modules (gi) (gi repository))

(eval-when (compile load eval)
  (require "Gio" "2.0")
  (require "Gtk" "4.0")
  ;; Before GtkApplication, whose application:new replaces GApplication's.
  (load-by-name "Gio" "Application")
  (load-by-name "Gio" "Resource")
  (load-by-name "Gio" "resources_register")
  (for-each (lambda (n) (load-by-name "Gtk" n))
            '("Application" "Builder" "Window" "Widget" "Button")))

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
  (let ((app (application:new "org.guile-gi.Resources" (number->application-flags 0))))
    (connect app activate show-window)
    (exit (application:run app (command-line)))))

(main)
