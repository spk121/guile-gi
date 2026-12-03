(use-modules (gi) (gi util)
             (oop goops)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "pango-structs")

(if (not (false-if-exception (begin (use-typelibs ("Pango" "1.0") ("PangoCairo" "1.0")) #t)))
    (begin
      (test-skip 20)))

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

;;; Attributes read through pango_attribute_as_int and the like, whose
;;; structs have no GType, so that those functions weren't bound.

(test-equal "an int attribute's value"
  700
  (attr-int:value (attribute:as-int (attr-weight-new 'bold))))

(test-equal "a float, string and color attribute's values"
  '(1.5 "Serif" (65535 0 32768))
  (list (attr-float:value (attribute:as-float (attr-scale-new 1.5)))
        (attr-string:value (attribute:as-string (attr-family-new "Serif")))
        (let ((c (attr-color:color (attribute:as-color (attr-foreground-new 65535 0 32768)))))
          (list (color:red c) (color:green c) (color:blue c)))))

(test-equal "a size attribute, in points and absolute"
  '((12288 #f) (12288 #t))
  (map (lambda (attr)
         (let ((size (attribute:as-size attr)))
           (list (attr-size:size size) (attr-size:absolute size))))
       (list (attr-size-new 12288) (attr-size-new-absolute 12288))))

(test-equal "a language, font description and font features attribute"
  '("de" "Sans Bold 10" "liga=0")
  (list (language:to-string
         (attr-language:value (attribute:as-language (attr-language-new (language-from-string "de")))))
        (font-description:to-string
         (attr-font-desc:desc (attribute:as-font-desc
                               (attr-font-desc-new (font-description-from-string "Sans Bold 10")))))
        (attr-font-features:features (attribute:as-font-features (attr-font-features-new "liga=0")))))

(test-equal "the attribute an attribute struct holds"
  "Mono"
  ;; A copy of the whole attribute, so it can be read again.
  (attr-string:value (attribute:as-string
                      (attr-string:attr (attribute:as-string (attr-family-new "Mono"))))))

(test-equal "an attribute of another kind"
  #f
  (attribute:as-int (attr-family-new "Serif")))

(test-assert "attribute structs are only read: no constructor or setters"
  (not (or (module-variable (current-module) 'make-attr-int)
           (module-variable (current-module) 'attr-int:set-value!))))

(test-assert "attribute structs survive collection"
  (begin
    (do ((i 0 (1+ i))) ((= i 2000))
      (attr-font-desc:desc (attribute:as-font-desc
                            (attr-font-desc-new (font-description-from-string "Sans 10"))))
      (attr-string:attr (attribute:as-string (attr-family-new "x"))))
    (gc) (gc)
    #t))

(test-equal "an attribute struct's class"
  '<PangoAttrInt>
  (class-name (class-of (attribute:as-int (attr-weight-new 'bold)))))

;;; PangoLogAttr, one-bit fields in an unsigned, which the typelib
;;; describes as sixteen whole fields.

(define (log-attrs-of text)
  (let ((layout (layout:new (font-map:create-context (font-map-get-default)))))
    (layout:set-text layout text -1)
    layout))

(define (positions pred attrs)
  (filter-map (lambda (i) (and (pred (vector-ref attrs i)) i))
              (iota (vector-length attrs))))

(test-equal "a layout's log attributes"
  '(12 (0 6) (5 11) (5 11))
  (let ((attrs (layout:get-log-attrs (log-attrs-of "Hello world"))))
    (list (vector-length attrs)
          (positions log-attr:is-word-start attrs)
          (positions log-attr:is-word-end attrs)
          (positions log-attr:is-white attrs))))

(test-equal "a layout's own log attributes"
  '(0 6)
  (positions log-attr:is-word-start
             (layout:get-log-attrs-readonly (log-attrs-of "Hello world"))))

(test-equal "make a PangoLogAttr and set its bits"
  '(#t #f #t #t #f)
  (let ((attr (make-log-attr #t #f #t)))
    (log-attr:set-is-white! attr #t)
    (list (log-attr:is-line-break attr) (log-attr:is-mandatory-break attr)
          (log-attr:is-char-break attr) (log-attr:is-white attr)
          (begin (log-attr:set-is-white! attr #f) (log-attr:is-white attr)))))

(test-equal "each bit is its own"
  ;; Setting the last field sets no other.
  '(#t #f)
  (let ((attr (make-log-attr)))
    (log-attr:set-break-removes-preceding! attr #t)
    (list (log-attr:break-removes-preceding attr)
          (log-attr:is-line-break attr))))

(test-equal "a PangoLogAttr's class"
  '<PangoLogAttr>
  (class-name (class-of (make-log-attr))))

(test-end "pango-structs")
