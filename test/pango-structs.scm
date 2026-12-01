(use-modules (gi) (gi util)
             (oop goops)
             (srfi srfi-64))

(test-begin "pango-structs")

(if (not (false-if-exception (begin (use-typelibs ("Pango" "1.0") ("PangoCairo" "1.0")) #t)))
    (begin
      (test-skip 6)))

(define (rectangle->list r)
  (map (lambda (field) (field r))
       (list rectangle:x rectangle:y rectangle:width rectangle:height)))

(test-equal "make a PangoRectangle"
  '(1 2 3 4)
  (rectangle->list (make-rectangle 1 2 3 4)))

(test-equal "an empty PangoRectangle"
  '(0 0 0 0)
  (rectangle->list (make-rectangle)))

(test-equal "set a PangoRectangle's field"
  7
  (let ((r (make-rectangle)))
    (rectangle:set-width! r 7)
    (rectangle:width r)))

(test-equal "extents-to-pixels fills in a rectangle"
  '(1 2 3 4)
  (let ((r (make-rectangle 1024 2048 3072 4096)))
    (extents-to-pixels r #f)
    (rectangle->list r)))

(test-equal "the extents of a layout"
  #t
  (let* ((context (font-map:create-context (font-map-get-default)))
         (layout (layout:new context))
         (ink (make-rectangle))
         (logical (make-rectangle)))
    (layout:set-text layout "Hello" -1)
    (layout:get-pixel-extents! layout ink logical)
    (equal? (list (rectangle:width logical) (rectangle:height logical))
            (call-with-values (lambda () (layout:get-pixel-size layout)) list))))

(test-equal "transform a rectangle"
  '(10 20 3 4)
  (let ((matrix (make <PangoMatrix>))
        (r (make-rectangle 0 0 3 4)))
    ;; The identity, then a translation.
    (matrix:set-xx! matrix 1.0)
    (matrix:set-yy! matrix 1.0)
    (matrix:translate matrix 10.0 20.0)
    (matrix:transform-pixel-rectangle! matrix r)
    (rectangle->list r)))

(test-end "pango-structs")
