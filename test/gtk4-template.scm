;;; Widgets defined in Scheme: register-type's #:class-init procedure
;;; receives a <GtkWidgetClass>, for templates, CSS names, layout
;;; managers and actions.  These need a display.

(use-modules (gi) (gi repository) (gi types) (gi util)
             (oop goops)
             (rnrs bytevectors)
             (srfi srfi-64))

(test-begin "gtk4-template")

(define have-display?
  (and (false-if-exception (require "Gtk" "4.0"))
       (false-if-exception (load-by-name "Gtk" "init_check"))
       (false-if-exception (init-check?))))

(unless have-display?
  (test-skip most-positive-fixnum))

(when have-display?
  (for-each (lambda (name) (load-by-name "Gtk" name))
            '("Widget" "WidgetClass" "Label" "Button" "BinLayout" "BuilderScope"
              "BuilderClosureFlags"))
  (require "GLib" "2.0")
  (load-by-name "GLib" "Bytes")
  (load-by-name "GLib" "Variant")
  (require "GObject" "2.0"))

(define (template-bytes class-name children)
  (bytes:new
   (string->utf8
    (string-append "<interface><template class=\"" class-name "\" parent=\"GtkWidget\">"
                   children "</template></interface>"))))

(define (widget-class-procedure class-name children)
  (lambda (class)
    (widget-class:set-template class (template-bytes class-name children))
    (widget-class:set-layout-manager-type class (get-gtype <GtkBinLayout>))))

(define class-init-arg #f)

(define <SchemeLabelBox>
  (and have-display?
       (register-type
        "SchemeLabelBox" <GtkWidget>
        #:class-init
        (lambda (class)
          (set! class-init-arg class)
          ((widget-class-procedure
            "SchemeLabelBox"
            "<child><object class=\"GtkLabel\" id=\"label\">
               <property name=\"label\">Hello</property></object></child>")
           class)
          (widget-class:bind-template-child-full class "label" #f 0)
          (widget-class:set-css-name class "schemelabelbox")))))

(define (make-label-box)
  (let ((box (make <SchemeLabelBox>)))
    (widget:init-template box)
    box))

(test-assert "class-init gets a GtkWidgetClass"
  (begin
    (make-label-box)
    (is-a? class-init-arg <GtkWidgetClass>)))

(test-equal "a CSS name"
  "schemelabelbox"
  (widget:get-css-name (make-label-box)))

(test-equal "a template child"
  "Hello"
  (let ((box (make-label-box)))
    (label:get-label (widget:get-template-child box (get-gtype <SchemeLabelBox>) "label"))))

(test-assert "a layout manager"
  (is-a? (widget:get-layout-manager (make-label-box)) <GtkBinLayout>))

;; Template signal handlers are looked up in the class's builder scope:
;; one in Scheme gives Scheme procedures.
(define clicks 0)
(define handlers
  `(("on_clicked" . ,(lambda (button) (set! clicks (1+ clicks))))))

(define <SchemeScope>
  (and have-display?
       (register-type
        "SchemeScope" <GObject>
        #:interfaces (list <GtkBuilderScope>)
        #:vfuncs `((create-closure
                    . ,(lambda (self builder name flags object)
                         (procedure->closure (assoc-ref handlers name))))))))

(define <SchemeButtonBox>
  (and have-display?
       (register-type
        "SchemeButtonBox" <GtkWidget>
        #:class-init
        (lambda (class)
          ((widget-class-procedure
            "SchemeButtonBox"
            "<child><object class=\"GtkButton\" id=\"button\">
               <signal name=\"clicked\" handler=\"on_clicked\"/></object></child>")
           class)
          (widget-class:set-template-scope class (make <SchemeScope>))))))

(test-equal "a template signal handler"
  2
  (let* ((box (make <SchemeButtonBox>)))
    (widget:init-template box)
    (button:clicked (widget:get-first-child box))
    (button:clicked (widget:get-first-child box))
    clicks))

(define activations '())

(define <SchemeActionBox>
  (and have-display?
       (register-type
        "SchemeActionBox" <GtkWidget>
        #:class-init
        (lambda (class)
          (widget-class:install-action
           class "box.greet" "s"
           (lambda (widget name parameter)
             (set! activations (cons (list name (variant:get-string parameter))
                                     activations))))))))

(test-equal "an action"
  '(("box.greet" "hi"))
  (let ((box (make <SchemeActionBox>)))
    (widget:activate-action? box "box.greet" (variant:new-string "hi"))
    activations))

(test-end "gtk4-template")
