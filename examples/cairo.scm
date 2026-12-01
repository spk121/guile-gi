;;; Drawing with guile-cairo in a GtkDrawingArea.  The draw function
;;; gets GTK's cairo context, which (gi compat)'s context->cairo turns
;;; into a guile-cairo context.

(use-modules (gi) (gi repository)
             (gi compat)
             (cairo)
             (srfi srfi-2))

(eval-when (compile load eval)
  (require "Gio" "2.0")
  (require "Gtk" "4.0")
  ;; Before GtkApplication, whose application:new replaces GApplication's.
  (load-by-name "Gio" "Application")
  (for-each (lambda (n) (load-by-name "Gtk" n))
            '("Application" "ApplicationWindow" "Window" "DrawingArea")))

(define* (rounded-rec #:key (xpadding 0) (ypadding 0) (radius 1)
                      (red 0.0) (blue 0.0) (green 0.0) (alpha 1.0))
  ;; A GtkDrawingAreaDrawFunc: the area, its cairo context, its size,
  ;; and the user data, which guile-gi gives as #f.
  (lambda (area %ctx area-width area-height user-data)
    (let ((x xpadding)
          (y ypadding)
          (width (- area-width (* 2 xpadding)))
          (height (- area-height (* 2 ypadding)))
          (ctx (context->cairo %ctx)))
      (and-let* (((>= width (* 2 radius)))
                 ((>= height (* 2 radius)))
                 (x+w (+ x width))
                 (y+h (+ y height))
                 (A (+ x radius))
                 (B (- x+w radius))
                 (C (+ y radius))
                 (D (- y+h radius)))
        (cairo-set-source-rgba ctx red green blue alpha)
        (cairo-new-path ctx)
        (cairo-move-to ctx A y)
        (cairo-line-to ctx B y)
        (cairo-curve-to ctx x+w y x+w y x+w C)
        (cairo-line-to ctx x+w D)
        (cairo-curve-to ctx x+w y+h x+w y+h B y+h)
        (cairo-line-to ctx A y+h)
        (cairo-curve-to ctx x y+h x y+h x D)
        (cairo-line-to ctx x C)
        (cairo-curve-to ctx x y x y A y)
        (cairo-fill ctx)))))

(define (show-window app)
  (let ((window (make <GtkApplicationWindow> #:application app
                      #:default-width 400 #:default-height 400))
        (drawing-area (make <GtkDrawingArea>)))
    (drawing-area:set-draw-func
     drawing-area
     (rounded-rec #:xpadding 25 #:ypadding 25 #:radius 75 #:red 1.0))
    (window:set-child window drawing-area)
    (window:present window)))

(define (main)
  (let ((app (application:new "org.guile-gi.Cairo" (number->application-flags 0))))
    (connect app activate show-window)
    (exit (application:run app (command-line)))))

(main)
