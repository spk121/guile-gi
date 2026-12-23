(use-modules (gi) (gi types) (gi util)
             (ice-9 match))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

;; GObject has a register-type of its own, which would hide
;; guile-gi's, so it is renamed out of the way.  GTK and Gio each have
;; an application:new; Gio's becomes %application:new, so that
;; application:new makes a GtkApplication.
(use-typelibs (("GObject" "2.0") #:renamer (protect 'register-type))
              (("Gio" "2.0") #:renamer (protect* '(application:new)))
              ("Gtk" "4.0"))

;; The window's children are described in GtkBuilder XML, its
;; template.  Usually the template is a file of its own, or a
;; resource; here it is a string.  The <template> element names the
;; class it is for, ButtonWindow, and the class it derives from.  The
;; button's `clicked' signal is connected to two handlers, by name:
;; print_hello and close_window.  The object="ButtonWindow" of
;; close_window says that its handler needs the window, which the
;; template calls by its class name.
(define template "
<interface>
  <template class=\"ButtonWindow\" parent=\"GtkApplicationWindow\">
    <property name=\"title\">Window</property>
    <property name=\"default-width\">200</property>
    <property name=\"default-height\">200</property>
    <child>
      <object class=\"GtkButton\">
        <property name=\"label\">Hello World</property>
        <signal name=\"clicked\" handler=\"print_hello\"/>
        <signal name=\"clicked\" handler=\"close_window\" object=\"ButtonWindow\"/>
      </object>
    </child>
  </template>
</interface>")

;; GTK asks the class's builder scope for each handler that the
;; template names, by calling the scope's create-closure virtual
;; function with the handler's name.  It returns a closure, which GTK
;; connects to the signal.  OBJECT is the object that the <signal>
;; element names, or #f if it names none.
(define (scope-create-closure self builder name flags object)
  (match name
    ("print_hello"
     ;; Called with the button that was clicked.
     (procedure->closure
      (lambda (button)
        (display "Hello World\n"))))
    ("close_window"
     ;; Called with the button too.  OBJECT is the window.
     (procedure->closure
      (lambda (button)
        (window:destroy object))))
    (_
     (error "The template names an unknown handler:" name))))

;; The builder scope's class.  A builder scope is an object that
;; implements the GtkBuilderScope interface.  #:interfaces says which
;; interfaces the new class implements, and #:vfuncs gives the
;; procedures that implement their virtual functions, by name.
(define <ButtonScope>
  (register-type
   "ButtonScope" <GObject>
   #:interfaces `(,<GtkBuilderScope>)
   #:vfuncs `((create-closure . ,scope-create-closure))))

;; GTK calls the window's close-request virtual function when the
;; window is asked to close.  Returning #f lets it close; #t would
;; keep it open.
(define (window-close-request window)
  (display "Goodbye\n")
  #f)

;; GLib calls this once, with the window's class, before the first
;; window is made.  It gives the class its template, and the builder
;; scope in which the template's handlers are found.  The template is
;; passed as a GBytes, which string->bytes, from (gi types), makes from
;; the string.
(define (window-class-init class)
  (widget-class:set-template class (string->bytes template))
  (widget-class:set-template-scope class (make <ButtonScope>)))

;; The window's class.  register-type makes a new class, ButtonWindow,
;; derived from GtkApplicationWindow.  #:class-init sets the class up,
;; and #:vfuncs overrides GtkWindow's close-request.
(define <ButtonWindow>
  (register-type
   "ButtonWindow" <GtkApplicationWindow>
   #:class-init window-class-init
   #:vfuncs `((close-request . ,window-close-request))))

;; Each window builds its children from the class's template when
;; widget:init-template is called, after it is made.
(define (make-button-window app)
  (let ((window (make <ButtonWindow> #:application app)))
    (widget:init-template window)
    window))

(define (main)
  ;; GTK's application:new makes the <GtkApplication>, with no flags.
  (let ((app (application:new "org.gtk.example"
                              '())))
    ;; When the application starts, it emits `activate'; its handler
    ;; makes a window and shows it.
    (connect app application:activate
             (lambda (app) (window:present (make-button-window app))))
    (application:run app (command-line))))

;; Run the script
(main)
