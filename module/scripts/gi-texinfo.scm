;; Copyright (C), 2019, 2026 Michael L. Gran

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

;;; Commentary:

;; Usage: gi-texinfo [OPTIONS] NAMESPACE-VERSION ...
;;
;; This program writes a Texinfo manual for the Guile-GI bindings of
;; each library that it is given, as NAMESPACE.texi.  The manuals
;; refer to each other.
;;
;; Example: gi-texinfo --html -o manuals GLib-2.0 GObject-2.0 Gio-2.0
;;
;; Options are:
;;
;;   -o, --output=DIRECTORY      Write the manuals in DIRECTORY, which is
;;                               made if need be.  By default, the
;;                               current directory.
;;       --html                  Also make HTML from each manual, with
;;                               makeinfo, in DIRECTORY/NAMESPACE/, and
;;                               write DIRECTORY/index.html, which
;;                               lists them.
;;   -d, --deprecated            Also document what the libraries mark
;;                               deprecated, which is only bound when
;;                               a typelib is loaded with #:deprecated?.
;;   -s, --skip-gir              Skip reading of the .gir XML files.
;;                               Doing so leaves out every description,
;;                               documenting only what the typelibs
;;                               alone say.  This is not recommended.

;;; Code:

(define-module (scripts gi-texinfo)
  #:use-module (ice-9 format)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 documentation)
  #:use-module (ice-9 match)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (sxml simple)
  #:use-module (gi documentation)
  #:export (gi-texinfo))

(define %summary "Write Texinfo manuals for Guile bindings of GObject-based libraries")

(define command-synopsis
  '((output    (single-char #\o) (value #t))
    (html)
    (skip-gir  (single-char #\s))
    (deprecated (single-char #\d))
    (help      (single-char #\h))))

(define (display-help)
  (display
   ((lambda (s)
      (substring s 1 (1- (string-length s))))
    (file-commentary (%search-load-path "scripts/gi-texinfo.scm")
                     "^;;; Commentary:"
                     ";;; Code:"
                     (let ((dirt (make-regexp "^;+ ?")))
                       (lambda (line)
                         (let ((m (regexp-exec dirt line)))
                           (if m (match:suffix m) ""))))))))

(define (fail fmt . args)
  (format (current-error-port) "gi-texinfo: ~?~%" fmt args)
  (exit EXIT_FAILURE))

;; "Gtk-4.0" => ("Gtk" "4.0")
(define (namespace+version str)
  (let ((i (string-index str #\-)))
    (unless (and i (> i 0) (< (1+ i) (string-length str)))
      (fail "~s is not NAMESPACE-VERSION, e.g. Gtk-4.0" str))
    (list (substring str 0 i) (substring str (1+ i)))))

(define (read-documentation namespace version deprecated? skip-gir?)
  (let ((documentation '()))
    (call-with-port (typelib namespace version #:deprecated? deprecated?)
      (lambda (port) (set! documentation (parse port documentation))))
    (unless skip-gir?
      (call-with-port (gir namespace version)
        (lambda (port) (set! documentation (parse port documentation)))))
    documentation))

(define (write-index output libraries)
  (call-with-output-file (string-append output "/index.html")
    (lambda (port)
      (display "<!DOCTYPE html>\n" port)
      (sxml->xml
       `(html (@ (lang "en"))
              (head (meta (@ (charset "utf-8")))
                    (meta (@ (name "viewport")
                             (content "width=device-width, initial-scale=1")))
                    (title "Guile-GI library manuals"))
              (body
               (h1 "Guile-GI library manuals")
               (p "These manuals document the procedures, types and so on "
                  "that Guile-GI makes for each library, when its typelib "
                  "is loaded.")
               (ul
                ,@(map (match-lambda
                         ((namespace version)
                          `(li (a (@ (href ,(string-append namespace "/index.html")))
                                  ,namespace " " ,version))))
                       libraries))))
       port)
      (newline port))
    #:encoding "UTF-8"))

(define (gi-texinfo . args)
  (let* ((p (getopt-long (cons "gi-texinfo" args) command-synopsis))
         (libraries (map namespace+version (option-ref p '() '())))
         (output (option-ref p 'output "."))
         (html? (option-ref p 'html #f))
         (deprecated? (option-ref p 'deprecated #f))
         (skip-gir? (option-ref p 'skip-gir #f)))
    (cond
     ((or (option-ref p 'help #f) (null? libraries))
      (display-help))
     (else
      (unless (zero? (system* "mkdir" "-p" output))
        (fail "cannot make the directory ~s" output))
      (let* ((docs (map (match-lambda
                          ((namespace version)
                           (read-documentation namespace version
                                               deprecated? skip-gir?)))
                        libraries))
             ;; Every manual can refer to any of the others.
             (links (append-map documentation-links docs)))
        (for-each
         (match-lambda*
           (((namespace version) doc)
            (with-output-to-file (string-append output "/" namespace ".texi")
              (lambda () (->texinfo doc #:links links #:manual namespace))
              #:encoding "UTF-8")))
         libraries docs))
      (when html?
        ;; makeinfo reads htmlxref.cnf in the current directory, to
        ;; find where the other manuals are.  A reference to another
        ;; manual's anchor goes to a file named after the anchor,
        ;; which makeinfo writes to redirect to the anchor's page.
        (with-output-to-file (string-append output "/htmlxref.cnf")
          (lambda ()
            (for-each (match-lambda
                        ((namespace version)
                         (format #t "~a node ../~a/~%" namespace namespace)))
                      libraries)))
        (for-each
         (match-lambda
           ((namespace version)
            (unless (zero? (system* "sh" "-c"
                                    (format #f "cd '~a' && makeinfo --html -o '~a' '~a.texi'"
                                            output namespace namespace)))
              (fail "makeinfo failed on ~a.texi" namespace))))
         libraries)
        (write-index output libraries))))))

(define main gi-texinfo)
