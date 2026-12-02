(use-modules (gi) (gi actions) (gi types) (gi util)
             (oop goops)
             (srfi srfi-64))

(test-begin "actions")

(use-typelibs (("GLib" "2.0") #:renamer (protect* '(test-equal test-assert test-skip format)))
              ("Gio" "2.0"))

(test-equal "an action that is activated"
  '(1 #f)
  (let ((group (simple-action-group:new))
        (calls '()))
    (add-action-entries group
                        `(("quit" ,(lambda (action parameter)
                                     (set! calls (cons parameter calls))))))
    (action-group:activate-action group "quit" #f)
    (list (length calls) (car calls))))

(test-equal "an action with a parameter"
  "hello"
  (let ((group (simple-action-group:new))
        (got #f))
    (add-action-entries group
                        `(("open" ,(lambda (action parameter)
                                     (set! got (variant:get-string parameter)))
                           "s")))
    (action-group:activate-action group "open" (variant:new-string "hello"))
    got))

(test-equal "a stateful action toggles by default"
  '(#f #t)
  (let ((group (simple-action-group:new)))
    (add-action-entries group '(("dark" #f #f "false")))
    (let ((before (variant:get-boolean? (action-group:get-action-state group "dark"))))
      (action-group:activate-action group "dark" #f)
      (list before (variant:get-boolean? (action-group:get-action-state group "dark"))))))

(test-equal "a stateful action with a change-state procedure"
  '(#t #f)
  (let ((group (simple-action-group:new))
        (requested #f))
    (add-action-entries group
                        `(("dark" #f #f "false"
                           ,(lambda (action value)
                              (set! requested (variant:get-boolean? value))))))
    (action-group:change-action-state group "dark" (variant:new-boolean #t))
    ;; The procedure didn't set the state, so it is unchanged.
    (list requested (variant:get-boolean? (action-group:get-action-state group "dark")))))

(test-equal "an initial state given as a GVariant"
  '(5 7)
  (let ((group (simple-action-group:new)))
    (add-action-entries group `(("volume" #f "i" ,(scheme->variant "i" 5))))
    (let ((before (variant->scheme (action-group:get-action-state group "volume"))))
      (action-group:activate-action group "volume" (scheme->variant "i" 7))
      (list before (variant->scheme (action-group:get-action-state group "volume"))))))

(test-error "an initial state that is neither text nor a GVariant"
  'wrong-type-arg
  (add-action-entries (simple-action-group:new) '(("volume" #f "i" 5))))

(test-equal "a name alone"
  '(#t)
  (let ((group (simple-action-group:new)))
    (add-action-entries group '("about"))
    (list (action-group:has-action? group "about"))))

(test-equal "the actions are returned"
  '("a" "b")
  (map action:get-name
       (add-action-entries (simple-action-group:new) '("a" ("b")))))

(test-error "an entry without a name"
  'wrong-type-arg
  (add-action-entries (simple-action-group:new) '((#f))))

(test-end "actions")
