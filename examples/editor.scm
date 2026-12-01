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
;;; A text view with two buttons, and a key controller that prints the
;;; keys pressed in it.

(use-modules (gi) (gi repository))

(eval-when (compile load eval)
  (require "Gio" "2.0")
  (require "Gtk" "4.0")
  ;; Before GtkApplication, whose application:new replaces GApplication's.
  (load-by-name "Gio" "Application")
  (for-each (lambda (n) (load-by-name "Gtk" n))
            '("Application" "ApplicationWindow" "Window" "Widget" "Box" "Button"
              "TextView" "TextBuffer" "TextIter" "EventController"
              "EventControllerKey")))

(define (print-goodbye widget)
  (display "Goodbye World\n"))

(define (print-key controller keyval keycode state)
  (format #t "key: ~s\n" keyval)
  ;; Not handled: the text view still gets the key.
  #f)

(define (show-window app)
  (let ((window (application-window:new app))
        (box (box:new 'vertical 6))
        (editor (text-view:new))
        (button-box (box:new 'horizontal 6))
        (button (button:new-with-label "Quit"))
        (button2 (button:new-with-label "Hello"))
        (keys (event-controller-key:new)))
    (widget:set-vexpand editor #t)
    (widget:set-hexpand editor #t)
    (box:append box editor)

    (widget:set-halign button-box 'end)
    (box:append button-box button2)
    (box:append button-box button)
    (box:append box button-box)

    (window:set-child window box)
    (window:set-title window "Window")
    (window:set-default-size window 200 200)

    (connect keys key-pressed print-key)
    (widget:add-controller editor keys)
    (connect button clicked print-goodbye)
    (connect button clicked (lambda _ (window:destroy window)))
    (connect button2 clicked
             (lambda _
               (let ((buffer (text-view:get-buffer editor))
                     (start (make <GtkTextIter>))
                     (end (make <GtkTextIter>)))
                 (text-buffer:get-bounds! buffer start end)
                 (write (text-buffer:get-text buffer start end #t))
                 (newline)
                 (text-buffer:set-text buffer "Hello, world" 12))))

    (widget:grab-focus? editor)
    (window:present window)))

(define (main)
  (let ((app (application:new "org.guile-gi.Editor" (number->application-flags 0))))
    (connect app activate show-window)
    (exit (application:run app (command-line)))))

(main)
