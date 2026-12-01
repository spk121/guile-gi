;;; A window described in builder.ui, loaded with GtkBuilder, whose
;;; buttons are then connected to Scheme procedures.

(use-modules (gi) (gi repository))

(eval-when (compile load eval)
  (require "Gio" "2.0")
  (require "Gtk" "4.0")
  ;; Before GtkApplication, whose application:new replaces GApplication's.
  (load-by-name "Gio" "Application")
  (for-each (lambda (n) (load-by-name "Gtk" n))
            '("Application" "Builder" "Window" "Widget" "Button")))

(define (print-hello button)
  (display "Hello World")
  (newline))

(define (this-directory)
  (dirname (or (current-filename) (car (command-line)))))

(define (show-window app)
  ;; Construct a GtkBuilder instance and load our UI description.
  (let* ((builder (builder:new-from-file (string-append (this-directory)
                                                        "/builder.ui")))
         (window (builder:get-object builder "window")))
    (window:set-application window app)
    ;; Connect the widgets to their signals and callbacks.
    (connect (builder:get-object builder "button1") clicked print-hello)
    (connect (builder:get-object builder "button2") clicked print-hello)
    (connect (builder:get-object builder "quit") clicked
             (lambda (button) (window:destroy window)))
    ;; Let's demonstrate that the signals and callbacks survive
    ;; garbage collection.
    (gc) (gc) (gc)
    (window:present window)))

(define (main)
  (let ((app (application:new "org.guile-gi.Builder" (number->application-flags 0))))
    (connect app activate show-window)
    (exit (application:run app (command-line)))))

(main)
