(define-module (empty-window empty-app-window)
  #:use-module (gi)
  #:export (empty-app-window-new))

(use-typelibs ("Gtk" "4.0"))

(define <EmptyAppWindow>
  (register-type
   "EmptyAppWindow"                     ; type name
   <GtkApplicationWindow>               ; parent_type
   #f                                   ; No additional properties
   #f))                                 ; No new signals

(define (empty-app-window-new app)
  (make <EmptyAppWindow> #:application app))
