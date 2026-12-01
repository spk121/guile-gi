(use-modules (gi) (gi types) (gi util)
             (rnrs bytevectors))

;; GLib's bytes:new holds the template.  GObject has a register-type of
;; its own, which would hide guile-gi's, so it is renamed out of the
;; way.  GTK and Gio each have an application:new; Gio's becomes
;; %application:new, so that application:new makes a GtkApplication.
(use-typelibs (("GLib" "2.0") #:select (bytes:new))
              (("GObject" "2.0") #:renamer (protect 'register-type))
              (("Gio" "2.0") #:renamer (protect* '(application:new)))
              ("Gtk" "4.0"))

;; The window's children are described in GtkBuilder XML, its
;; template.  Usually the template is a file of its own, or a
;; resource; here it is a string.  The <template> element names the
;; class it is for, ButtonWindow, and the class it derives from.  The
;; button's `clicked' signal is connected to two handlers by name,
;; and each is passed the window, which the template refers to by its
;; class name, rather than the button.
(define template "
<interface>
  <template class=\"ButtonWindow\" parent=\"GtkApplicationWindow\">
    <property name=\"title\">Window</property>
    <property name=\"default-width\">200</property>
    <property name=\"default-height\">200</property>
    <child>
      <object class=\"GtkButton\">
        <property name=\"label\">Hello World</property>
        <signal name=\"clicked\" handler=\"print_hello\" object=\"ButtonWindow\"/>
        <signal name=\"clicked\" handler=\"close_window\" object=\"ButtonWindow\"/>
      </object>
    </child>
  </template>
</interface>")

;; The handlers that the template names, as an association list.  A
;; handler gets the object that its <signal> element names, here the
;; window, followed by the signal's own arguments, here the button.
(define handlers
  `(("print_hello" . ,(lambda (window button) (display "Hello World\n")))
    ("close_window" . ,(lambda (window button) (window:destroy window)))))

;; GTK finds a template's handlers in its class's builder scope, an
;; object that implements the GtkBuilderScope interface.  Its
;; create-closure virtual function turns a handler's name into a
;; closure.  This class implements that interface in Scheme:
;; #:interfaces says which interfaces the class implements, and
;; #:vfuncs gives the procedures that implement their virtual
;; functions.
(define <ButtonScope>
  (register-type
   "ButtonScope" <GObject>
   #:interfaces (list <GtkBuilderScope>)
   #:vfuncs
   `((create-closure
      . ,(lambda (self builder name flags object)
           ;; OBJECT is what the <signal> element names, or #f.
           (let ((handler (assoc-ref handlers name)))
             (procedure->closure
              (lambda args (apply handler object args)))))))))

;; The window itself.  register-type makes a new class, ButtonWindow,
;; derived from GtkApplicationWindow.  GLib calls the #:class-init
;; procedure once, with the class, before the first window is made:
;; it gives the class its template and its builder scope.  #:vfuncs
;; overrides a virtual function of GtkWindow, close-request, which
;; GTK calls when the window is asked to close.
(define <ButtonWindow>
  (register-type
   "ButtonWindow" <GtkApplicationWindow>
   #:class-init
   (lambda (class)
     (widget-class:set-template class (bytes:new (string->utf8 template)))
     (widget-class:set-template-scope class (make <ButtonScope>)))
   #:vfuncs
   `((close-request
      . ,(lambda (window)
           (display "Goodbye\n")
           ;; #f lets the window close; #t would keep it open.
           #f)))))

;; Each window builds its children from the class's template when
;; widget:init-template is called, after it is made.
(define (make-button-window app)
  (let ((window (make <ButtonWindow> #:application app)))
    (widget:init-template window)
    window))

(define (main)
  ;; GTK's application:new makes the <GtkApplication>, with no flags.
  (let ((app (application:new "org.gtk.example"
                              (number->application-flags 0))))
    ;; When the application starts, it emits `activate'; its handler
    ;; makes a window and shows it.
    (connect app application:activate
             (lambda (app) (window:present (make-button-window app))))
    (application:run app (command-line))))

;; Run the script
(main)
