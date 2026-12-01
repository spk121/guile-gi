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

;; GActionEntry describes an action with C function pointers, so
;; g_action_map_add_action_entries can't be bound.  add-action-entries
;; does the same from a list.

(define-module (gi actions)
  #:use-module ((gi) #:select (use-typelibs (connect . connect-signal)))
  #:export (add-action-entries))

(use-typelibs (("GLib" "2.0") #:select (variant:parse variant-type:new))
              (("Gio" "2.0") #:select (simple-action:new
                                       simple-action:new-stateful
                                       action-map:add-action
                                       activate change-state)))

;; Adds an action to ACTION-MAP for each of ENTRIES, as
;; g_action_map_add_action_entries would.  An entry is a list of an
;; action's name and, optionally, its activate procedure, its parameter
;; type and state in GVariant text form, and its change-state
;; procedure, any of which may be #f.  The procedures are called with
;; the action and the parameter or new state.  Returns the actions.
(define (add-action-entries action-map entries)
  (define* (add name #:optional activate-proc parameter-type state change-state-proc)
    (unless (string? name)
      (scm-error 'wrong-type-arg "add-action-entries"
                 "Wrong type argument (expecting an action's name): ~S"
                 (list name) (list name)))
    (let* ((type (and parameter-type (variant-type:new parameter-type)))
           (action (if state
                       (simple-action:new-stateful name type (variant:parse #f state #f))
                       (simple-action:new name type))))
      (when activate-proc
        (connect-signal action activate activate-proc))
      (when change-state-proc
        (connect-signal action change-state change-state-proc))
      (action-map:add-action action-map action)
      action))
  (map (lambda (entry)
         (if (pair? entry)
             (apply add entry)
             (add entry)))
       entries))
