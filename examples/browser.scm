;; Copyright (C) 2019  Michael L. Gran
;; Copyright (C) 2019  Jan (janneke) Nieuwenhuizen <janneke@gnu.org>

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
;;; A web browser: a WebKit web view in a GTK 4 application window.
;;; WebKit 6.0 is WebKitGTK for GTK 4.

(use-modules (gi) (gi util))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

;; GTK and Gio each have an application:new; Gio's becomes %application:new.
(use-typelibs
 (("GObject" "2.0") #:select ())
 (("Gio" "2.0") #:renamer (protect* '(application:new)))
 ("Gtk" "4.0")
 ("WebKit" "6.0"))

(define (show-window app)
  (let ((window (application-window:new app))
        (browser (web-view:new)))
    (window:set-title window "Browser")
    (window:set-default-size window 600 400)
    (window:set-child window browser)
    (web-view:load-uri browser "https://www.gnu.org/software/guile/")
    (window:present window)))

(define (main)
  (let ((app (application:new "org.guile-gi.Browser" '())))  ; no GApplicationFlags
    (connect app application:activate show-window)
    (exit (application:run app (command-line)))))

(main)
