;; Copyright (C), 2018, 2019 Michael L. Gran

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
(define-module (gi)
  #:use-module (gi core-generics)
  #:use-module (gi oop)
  #:use-module (gi types)
  #:use-module (gi repository)
  #:use-module (oop goops)
  #:use-module (srfi srfi-26)
  #:re-export (<signal>
               make-signal
               connect
               connect-after
               set-properties!
               ;; re-export some GOOPS stuff, so that we don't have to import all of it
               is-a?
               define-method
               ;; core-generics
               command-line equal? format write quit send shutdown
               ;; types
               G_TYPE_NONE
               G_TYPE_CHAR G_TYPE_UCHAR
               G_TYPE_BOOLEAN
               G_TYPE_INT G_TYPE_UINT
               G_TYPE_INT64 G_TYPE_UINT64
               G_TYPE_ENUM G_TYPE_FLAGS
               G_TYPE_FLOAT G_TYPE_DOUBLE
               G_TYPE_OBJECT G_TYPE_STRING
               G_TYPE_POINTER
               <string>
               <GObject> <GInterface> <GParam> <GBoxed> <GIBaseInfo>
               <GVariant> <GValue> <GClosure>
               enum->number flags->number
               transform procedure->closure
               gobject-release-policy set-gobject-release-policy!
               drain-gobject-releases pending-gobject-release-count)
  #:replace ((%new . make))
  #:export (use-typelibs
            register-type
            %before-function-hook
            %before-callback-hook
            %before-c-callback-hook))

(define (subclass? type-a type-b)
  (memq type-b (class-precedence-list type-a)))

(define (%typelib-module-name lib version)
  (list 'gi (string->symbol (string-append lib "-" version))))

(define (%gi->module-use form subform lib version params)
  (cond
   ((not (string? (syntax->datum lib)))
    (syntax-violation #f "unexpected library (not a string)"
                      form subform))
   ((not (string? (syntax->datum version)))
    (syntax-violation #f "unexpected version (not a string)"
                      form subform))
   (else
    (let ((module (datum->syntax form (%typelib-module-name (syntax->datum lib)
                                                            (syntax->datum version)))))
      #`(#,module #,@params)))))

;; Split the options of a use-typelibs clause into the value of
;; #:deprecated?, as syntax, and the options that are for use-modules.
(define (%split-typelib-options form subform params)
  (let loop ((params params)
             (deprecated #'#f)
             (rest '()))
    (syntax-case params ()
      (() (values deprecated (reverse rest)))
      ((key value . more)
       (eq? (syntax->datum #'key) #:deprecated?)
       (loop #'more #'value rest))
      ((key)
       (eq? (syntax->datum #'key) #:deprecated?)
       (syntax-violation #f "#:deprecated? needs a value" form subform))
      ((param . more)
       (loop #'more deprecated (cons #'param rest))))))

(define (%gi->module-def form subform lib version deprecated)
  (cond
   ((not (string? (syntax->datum lib)))
    (syntax-violation #f "unexpected library (not a string)"
                      form subform))
   ((not (string? (syntax->datum version)))
    (syntax-violation #f "unexpected version (not a string)"
                      form subform))
   (else
    (let ((module (datum->syntax form (%typelib-module-name (syntax->datum lib)
                                                            (syntax->datum version)))))

      ;; A module that exists may still lack what is deprecated.
      #`(let ((deprecated? #,deprecated))
          (when (or deprecated? (not (resolve-module '#,module #:ensure #f)))
            (typelib->module '#,module #,lib #,version
                             #:deprecated? deprecated?)))))))

(define-syntax use-typelibs
  (lambda (x)
    (syntax-case x ()
      ((_ lib ...)
       (let ((module-defs
              (map
               (lambda (lib)
                 (syntax-case lib ()
                   ((typelib version)
                    (%gi->module-def x lib #'typelib #'version #'#f))
                   (((typelib version) param ...)
                    (call-with-values
                        (lambda () (%split-typelib-options x lib #'(param ...)))
                      (lambda (deprecated params)
                        (%gi->module-def x lib #'typelib #'version deprecated))))))
               #'(lib ...)))
             (module-uses
              (map
               (lambda (lib)
                 (syntax-case lib ()
                   ((typelib version)
                    (%gi->module-use x lib #'typelib #'version '()))
                   (((typelib version) param ...)
                    (call-with-values
                        (lambda () (%split-typelib-options x lib #'(param ...)))
                      (lambda (deprecated params)
                        (%gi->module-use x lib #'typelib #'version params))))))
               #'(lib ...))))
         #`(eval-when (expand load eval)
             #,@module-defs
             (use-modules #,@module-uses)))))))

(load-extension "libguile-gi" "gig_init")

(define (%new type . rest)
  (cond
   ((subclass? type <GObject>)
    ((@@ (gi oop) %make-gobject) type rest))
   ((subclass? type <GBoxed>)
    ((@@ (gi types) %allocate-boxed) type))
   ((subclass? type <GEnum>)
    (error "use symbol->enum or number->enum instead"))
   ((subclass? type <GFlags>)
    (error "use list->flags or number->flags instead"))
   (else
    (apply make type rest))))

(define* (register-type name parent #:optional properties signals
                        #:key (vfuncs '()) (interfaces '()) class-init)
  ;; VFUNCS is a list of (NAME . PROCEDURE) overriding the virtual
  ;; functions of PARENT, its ancestors, or INTERFACES, a list of
  ;; interface classes for the new type to implement.  CLASS-INIT, if
  ;; given, is called with the new class's class struct when GLib sets
  ;; the class up, before its first instance is made.
  (cond
   ((subclass? parent <GObject>)
    ((@@ (gi oop) %define-object-type) name parent properties signals interfaces
     ;; Defined by the extension when it is loaded.
     ((module-ref (resolve-module '(gi)) '%vfunc-overrides) parent interfaces vfuncs)
     class-init))
   (else
    (scm-error 'wrong-type-arg "register-type"
               "cannot define a class with parent ~S" (list parent) (list parent)))))

(when (defined? 'gcov-reset)
  (export gcov-reset))
(when (defined? 'gcov-dump)
  (export gcov-dump))
