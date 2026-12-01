;;; Stand-ins for GTK functions that take variable arguments.  These
;;; need GTK, but no display.

(use-modules (gi) (gi repository) (gi types) (gi util) (gi gtk-helpers)
             (oop goops)
             (srfi srfi-64))

(test-begin "gtk-helpers")

(define have-gtk? (false-if-exception (begin (require "Gtk" "4.0") #t)))

(unless have-gtk?
  (test-skip most-positive-fixnum))

(when have-gtk?
  (for-each (lambda (name) (load-by-name "Gtk" name))
            '("TextBuffer" "TextTag" "TextTagTable" "TextIter"
              "TreeModel" "TreeIter" "ListStore" "TreeStore")))

(define (buffer-with-text text)
  (let ((buffer (text-buffer:new #f))
        (end (make <GtkTextIter>)))
    (text-buffer:get-end-iter! buffer end)
    (text-buffer:insert buffer end text -1)
    buffer))

(define (iter-at buffer offset)
  (let ((iter (make <GtkTextIter>)))
    (text-buffer:get-iter-at-offset! buffer iter offset)
    iter))

(test-equal "create a tag with properties"
  '("bold" 700 #t)
  (let* ((buffer (text-buffer:new #f))
         (tag (text-buffer-create-tag buffer "bold" #:weight 700)))
    (list (text-tag:name tag) (text-tag:weight tag)
          (eq? tag (text-tag-table:lookup (text-buffer:get-tag-table buffer) "bold")))))

(test-assert "create an anonymous tag"
  (let ((tag (text-buffer-create-tag (text-buffer:new #f) #f #:weight 700)))
    (not (text-tag:name tag))))

(test-equal "insert text with tags, by tag or by name"
  '("ab12cd" #f #t #t #f 4)
  (let* ((buffer (buffer-with-text "abcd"))
         (bold (text-buffer-create-tag buffer "bold" #:weight 700))
         (italic (text-buffer-create-tag buffer "italic" #:style 'italic))
         (iter (iter-at buffer 2)))
    (text-buffer-insert-with-tags buffer iter "12" bold "italic")
    (list (text-buffer:get-text buffer (iter-at buffer 0) (iter-at buffer 6) #f)
          (text-iter:has-tag? (iter-at buffer 1) bold)
          (text-iter:has-tag? (iter-at buffer 2) bold)
          (text-iter:has-tag? (iter-at buffer 3) italic)
          (text-iter:has-tag? (iter-at buffer 4) bold)
          ;; The iterator is at the end of the inserted text.
          (text-iter:get-offset iter))))

(define (column store iter n)
  (let ((value (make <GValue>)))
    (tree-model:get-value! store iter n value)
    (value)))

(test-equal "set columns of a list store row"
  '("name" 42)
  (let* ((store (list-store:new (vector G_TYPE_STRING G_TYPE_INT)))
         (iter (make <GtkTreeIter>)))
    (list-store:append! store iter)
    (list-store-set! store iter 0 "name" 1 42)
    (list (column store iter 0) (column store iter 1))))

(test-equal "set columns of a tree store row"
  '(#t "leaf")
  (let* ((store (tree-store:new (vector G_TYPE_BOOLEAN G_TYPE_STRING)))
         (iter (make <GtkTreeIter>)))
    (tree-store:append! store iter #f)
    (tree-store-set! store iter 0 #t 1 "leaf")
    (list (column store iter 0) (column store iter 1))))

;; The row changed once for each column, showing it half set.
(test-equal "a row changes once, with every column set"
  '(("name" 42))
  (let* ((store (list-store:new (vector G_TYPE_STRING G_TYPE_INT)))
         (iter (make <GtkTreeIter>))
         (seen '()))
    (list-store:append! store iter)
    (connect store row-changed
             (lambda (model path changed)
               (set! seen (cons (list (column model changed 0) (column model changed 1))
                                seen))))
    (list-store-set! store iter 0 "name" 1 42)
    seen))

(test-equal "a value of the wrong type for its column"
  'wrong-type-arg
  (let* ((store (list-store:new (vector G_TYPE_INT)))
         (iter (make <GtkTreeIter>)))
    (list-store:append! store iter)
    (catch #t (lambda () (list-store-set! store iter 0 "not a number") 'no-error)
      (lambda (key . args) key))))

(test-end "gtk-helpers")
