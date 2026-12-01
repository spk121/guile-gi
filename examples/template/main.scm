;;; A GTK 4 application whose window is defined by a template.
;;;
;;; GreeterWindow is a GtkApplicationWindow defined in Scheme.  Its
;;; children are described in window.ui, which its class takes as its
;;; template, so that each window made of it is built from that file.
;;; It shows
;;;
;;;  - register-type's #:class-init, which sets up the class: its
;;;    template, the children bound by name, the scope in which the
;;;    template's handlers are found, and an action;
;;;  - a property of the window, which a label in the template follows
;;;    through an expression binding;
;;;  - #:vfuncs, overriding a virtual function of GtkWindow;
;;;  - #:interfaces, implementing GtkBuilderScope in Scheme, so that the
;;;    template's handler names are Scheme procedures.
;;;
;;; Run it from the top of the build tree with
;;;
;;;   tools/uninstalled-env guile examples/template/main.scm

(use-modules (gi) (gi repository) (gi util)
             (ice-9 binary-ports)
             (ice-9 format)
             (oop goops))

(eval-when (compile load eval)
  (use-typelibs (("GLib" "2.0") #:select (bytes:new))
                (("GObject" "2.0") #:renamer (protect register-type)))
  (require "Gio" "2.0")
  (require "Gtk" "4.0")
  ;; Before GtkApplication, whose application:new replaces GApplication's.
  (load-by-name "Gio" "Application")
  (for-each (lambda (name) (load-by-name "Gtk" name))
            '("Application" "ApplicationWindow" "Window" "Widget" "WidgetClass"
              "BuilderScope" "BuilderClosureFlags" "Editable" "Entry" "Label")))

(define (this-directory)
  (dirname (or (current-filename) (car (command-line)))))

(define (read-template file)
  (bytes:new (call-with-input-file (string-append (this-directory) "/" file)
               get-bytevector-all #:binary #t)))

;;; The template's handlers

;; Each is called with the object that the template's <signal> element
;; names, here the window, and then the signal's arguments.
(define (greet window . _)
  (let* ((entry (template-child window "name_entry"))
         (name (string-trim-both (editable:get-text entry))))
    (unless (string-null? name)
      (label:set-label (template-child window "greeting")
                       (format #f "Hello, ~a!" name))
      (set! (greetings window) (1+ (greetings window))))))

;; Called by the expression binding in the template, with the object
;; the expression is evaluated for and the greetings property.
(define (describe-count this count)
  (format #f "~d greeting~:p so far." count))

(define handlers
  `(("greet" . ,greet)
    ("describe_count" . ,describe-count)))

;; A GtkBuilderScope that finds handlers in the list above.
(define <GreeterScope>
  (register-type
   "GreeterScope" <GObject>
   #:interfaces (list <GtkBuilderScope>)
   #:vfuncs
   `((create-closure
      . ,(lambda (self builder name flags object)
           (let ((handler (or (assoc-ref handlers name)
                              (error "no such handler" name))))
             (procedure->closure
              (if object
                  (lambda args (apply handler object args))
                  handler))))))))

;;; The window

(define greetings
  (param-spec-int "greetings" "Greetings" "How many have been greeted"
                  0 (1- (expt 2 31)) 0 (list->param-flags '(readwrite))))

(define <GreeterWindow>
  (register-type
   "GreeterWindow" <GtkApplicationWindow>
   (list greetings)
   #:class-init
   (lambda (class)
     (widget-class:set-template class (read-template "window.ui"))
     ;; Children found by template-child, below.
     (widget-class:bind-template-child-full class "name_entry" #f 0)
     (widget-class:bind-template-child-full class "greeting" #f 0)
     (widget-class:set-template-scope class (make <GreeterScope>))
     ;; The action of the header bar's button.
     (widget-class:install-action
      class "greeter.reset" #f
      (lambda (window action parameter)
        (editable:set-text (template-child window "name_entry") "")
        (label:set-label (template-child window "greeting") "Hello, nobody yet.")
        (set! (greetings window) 0))))
   #:vfuncs
   ;; Asked before the window closes: returning #t would keep it open.
   `((close-request
      . ,(lambda (window)
           (format #t "Greeted ~d time~:p.~%" (greetings window))
           #f)))))

(define (template-child window id)
  (widget:get-template-child window (get-gtype <GreeterWindow>) id))

(define (make-greeter-window app)
  (let ((window (make <GreeterWindow> #:application app)))
    ;; Each instance builds its children from the class's template.
    (widget:init-template window)
    window))

;;; The application

(define (main)
  (let ((app (application:new "org.guile-gi.TemplateExample"
                              (list->application-flags '(default-flags)))))
    (connect app activate
             (lambda (app) (window:present (make-greeter-window app))))
    (exit (application:run app (command-line)))))

(main)
