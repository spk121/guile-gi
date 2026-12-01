;; Copyright (C) 2026 Michael L. Gran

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

;; Stand-ins for GTK functions that take variable arguments, and so
;; aren't bound: gtk_text_buffer_create_tag,
;; gtk_text_buffer_insert_with_tags and gtk_list_store_set.  They work
;; with GTK 3 or 4, whichever the program requires: the GTK entries
;; they use are loaded into a module of their own when first needed.

(define-module (gi gtk-helpers)
  ;; (gi)'s make makes GObjects and boxed values.
  #:use-module ((gi) #:select (make))
  #:use-module ((gi repository) #:select (require load-by-name))
  #:use-module ((gi types) #:select (<GValue> get-gtype))
  #:use-module (oop goops)
  #:export (text-buffer-create-tag
            text-buffer-insert-with-tags
            list-store-set!
            tree-store-set!))

(define gtk-module (make-module))
(define gtk-loaded? #f)

(define (load-gtk!)
  (unless gtk-loaded?
    (save-module-excursion
     (lambda ()
       (set-current-module gtk-module)
       ;; The version the program required, or the newest.
       (require "Gtk")
       (for-each (lambda (name) (load-by-name "Gtk" name))
                 '("TextBuffer" "TextTag" "TextTagTable" "TextIter"
                   "TreeModel" "ListStore" "TreeStore"))))
    (set! gtk-loaded? #t)))

;; The GTK procedure or class named by the first of NAMES that is bound:
;; the name of a function that returns a boolean ends in ? in GTK 4,
;; but not in GTK 3, where it returns nothing.
(define (gtk . names)
  (load-gtk!)
  (let loop ((names names))
    (cond ((null? names) (error "guile-gi: not in GTK:" names))
          ((module-variable gtk-module (car names)) => variable-ref)
          (else (loop (cdr names))))))

;; Makes a GtkTextTag named NAME, or anonymous if NAME is #f, with the
;; properties given as keywords and values, and adds it to BUFFER's tag
;; table, as gtk_text_buffer_create_tag does.  Returns the tag.
(define (text-buffer-create-tag buffer name . properties)
  (let ((tag (apply make (gtk '<GtkTextTag>)
                    (if name (cons* #:name name properties) properties)))
        (table ((gtk 'text-buffer:get-tag-table) buffer)))
    ((gtk 'text-tag-table:add? 'text-tag-table:add) table tag)
    tag))

;; Inserts TEXT at ITER in BUFFER, and applies TAGS to it, as
;; gtk_text_buffer_insert_with_tags does.  A tag is a GtkTextTag or the
;; name of one in BUFFER's tag table.  ITER is moved to the end of the
;; inserted text.
(define (text-buffer-insert-with-tags buffer iter text . tags)
  (let ((start-offset ((gtk 'text-iter:get-offset) iter))
        (start (make (gtk '<GtkTextIter>))))
    ((gtk 'text-buffer:insert) buffer iter text -1)
    ((gtk 'text-buffer:get-iter-at-offset!) buffer start start-offset)
    (for-each (lambda (tag)
                (if (string? tag)
                    ((gtk 'text-buffer:apply-tag-by-name) buffer tag start iter)
                    ((gtk 'text-buffer:apply-tag) buffer tag start iter)))
              tags)))

;; Sets the columns of the row ITER points at in MODEL, given as column
;; numbers and values, with SET, which takes a vector of the columns
;; and one of their values, converted to the columns' types first.  As
;; with the native setters, the row changes once, with every column.
(define (set-columns! set model iter columns-and-values)
  (let loop ((rest columns-and-values) (columns '()) (values '()))
    (cond
     ((null? rest)
      (set model iter (list->vector (reverse columns)) (list->vector (reverse values))))
     ((null? (cdr rest)) (error "guile-gi: a column without a value:" (car rest)))
     (else
      (let ((column (car rest))
            (value (make <GValue>)))
        (set! (value ((gtk 'tree-model:get-column-type) model column)) (cadr rest))
        (loop (cddr rest) (cons column columns) (cons value values)))))))

;; Sets columns of the row ITER points at in STORE, as gtk_list_store_set
;; does: (list-store-set! store iter 0 "name" 1 42).
(define (list-store-set! store iter . columns-and-values)
  (set-columns! (gtk 'list-store:set) store iter columns-and-values))

;; Likewise for a GtkTreeStore, as gtk_tree_store_set does.
(define (tree-store-set! store iter . columns-and-values)
  (set-columns! (gtk 'tree-store:set) store iter columns-and-values))
