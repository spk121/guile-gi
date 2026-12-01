(define-module (empty-window empty-app)
  #:use-module (gi)
  #:use-module (gi util)
  #:use-module (oop goops)
  #:use-module (empty-window empty-app-window)
  #:export(empty-app-new))

;; GTK and Gio each have an application:new; Gio's becomes %application:new.
(use-typelibs (("Gio" "2.0") #:renamer (protect* '(application:new)))
              ("Gtk" "4.0"))

(define <EmptyApp>
  (register-type
   "EmptyApp"                           ; type name
   <GtkApplication>                     ; parent_type
   #f                                   ; No additional properties
   #f))                                 ; No new signals

(define (empty-app-init app)
  #f)

(define (empty-app-activate app)
  (window:present (empty-app-window-new app)))

(define (empty-app-new)
  (let ((app
         (make <EmptyApp> #:application-id "org.gtk.exampleapp"
               #:flags (number->application-flags 4))))
    (connect app application:activate empty-app-activate)
    app))
