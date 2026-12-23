;;; Widgets made in Scheme and given to a GtkBuilder by name, then found
;;; through the builder as if they had come from a UI file.

(use-modules (gi) (gi util))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

;; GTK and Gio each have an application:new; Gio's becomes %application:new.
(use-typelibs
 (("GObject" "2.0") #:select ())
 (("Gio" "2.0") #:renamer (protect* '(application:new)))
 ("Gtk" "4.0"))

(define (make-builder app)
  (let* ((builder (make <GtkBuilder>))
         (window (make <GtkApplicationWindow> #:application app #:title "Grid"))
         (grid (make <GtkGrid> #:margin-top 10 #:margin-bottom 10
                     #:margin-start 10 #:margin-end 10))
         (button1 (make <GtkButton> #:label "Button 1"))
         (button2 (make <GtkButton> #:label "Button 2"))
         (quit-button (make <GtkButton> #:label "Quit")))
    (window:set-child window grid)
    (grid:attach grid button1 0 0 1 1)
    (grid:attach grid button2 1 0 1 1)
    (grid:attach grid quit-button 0 1 2 1)
    (builder:expose-object builder "window" window)
    (builder:expose-object builder "grid" grid)
    (builder:expose-object builder "button1" button1)
    (builder:expose-object builder "button2" button2)
    (builder:expose-object builder "quit" quit-button)
    builder))

(define (print-hello button)
  (display "Hello World")
  (newline))

(define (show-window app)
  (let* ((builder (make-builder app))
         (window (builder:get-object builder "window")))
    (connect (builder:get-object builder "button1") clicked print-hello)
    (connect (builder:get-object builder "button2") clicked print-hello)
    (connect (builder:get-object builder "quit") clicked
             (lambda (button) (window:destroy window)))
    ;; The window, its children and their handlers survive collection.
    (gc) (gc) (gc)
    (window:present window)))

(define (main)
  (let ((app (application:new "org.guile-gi.BuilderManual"
                              '())))  ; no GApplicationFlags
    (connect app application:activate show-window)
    (exit (application:run app (command-line)))))

(main)
