(use-modules (gi) (gi repository) (gi util)
             (oop goops)
             (system foreign)
             (srfi srfi-64))

(test-begin "oop")

(use-typelibs (("GObject" "2.0") #:renamer (protect register-type)))

(define test-param #f)
(define test-signal #f)
(define test-detailed-signal #f)
(define <TestClass> #f)

(test-assert "register-type"
  (begin
    (set! test-signal
          (make-signal
           #:name "test-signal"
           #:return-type G_TYPE_NONE))

    (set! test-detailed-signal
          (make-signal
           #:name "test-detailed-signal"
           #:flags (list->signal-flags '(detailed))
           #:return-type G_TYPE_NONE))

    (set! test-param
          (param-spec-int
           "test-param"
           "test-param"
           "This is a test parameter"
           -200 200 0
           (list->param-flags '(readwrite))))

    (set! <TestClass>
          (register-type
           "TestClass"
           <GObject>
           (list test-param)
           (list test-signal test-detailed-signal)))))

(unless (test-passed?)
  (test-skip most-positive-fixnum))

(define object #f)

(test-assert "create object"
  (set! object (make <TestClass>)))

(unless (test-passed?)
  (test-skip most-positive-fixnum))

(test-equal "set property"
  200
  (begin
    (set! (test-param object) 200)
    (test-param object)))

(test-error "set invalid value"
  #t
  (set! (test-param object) -400))

(test-equal "an invalid value leaves the property be"
  200
  (begin
    (false-if-exception (set! (test-param object) -400))
    (test-param object)))

(test-error "make with an invalid value"
  #t
  (make <TestClass> #:test-param 1000))

(test-equal "bind-property"
  -100
  (let ((object2 (make <TestClass>))
        (transformer (procedure->closure
                      (lambda (binding src dst) (values #t (- src)))
                      #*001)))
    (bind-property-full object "test-param"
                        object2 "test-param"
                        (list->binding-flags '(default))
                        transformer
                        transformer)
    (set! (test-param object) 100)
    (test-param object2)))

(test-assert "simple signal"
  (let ((success #f))
    (connect object test-signal (lambda _ (set! success #t)))
    (test-signal object)
    success))

(let ((detail-fired #f)
      (wrong-detail-fired #f))
  (test-assert "connect detailed"
    (begin
      (connect object test-detailed-signal 'detail
               (lambda _ (set! detail-fired #t)))
      (connect object test-detailed-signal 'wrong-detail
               (lambda _ (set! wrong-detail-fired #t)))

      (test-detailed-signal object 'detail)))

  (unless (test-passed?)
    (test-skip 2))

  (test-equal "detail fired"
    #t detail-fired)

  (test-assert "wrong detail not fired" (not wrong-detail-fired)))

(test-assert "blocked signal"
  (let ((blocked #t))
    (signal-handler-block
     object
     (connect object test-signal (lambda _ (set! blocked #f))))
    (test-signal object)
    blocked))

(test-error "connect unknown signal"
  #t
  (connect object
           (make-signal #:name "no-such-signal" #:return-type G_TYPE_NONE)
           (lambda _ #t)))

;; A user-defined type derived from another user-defined type, each
;; with a property of its own.
(define sub-param
  (param-spec-string "sub-param" "sub-param" "A string parameter" "default"
                     (list->param-flags '(readwrite))))

(define <TestSubClass>
  (register-type "TestSubClass" <TestClass> (list sub-param) '()))

(test-equal "subclass property defaults"
  '(0 "default")
  (let ((sub (make <TestSubClass>)))
    (list (test-param sub) (sub-param sub))))

(test-equal "subclass properties are independent"
  '(150 "changed")
  (let ((sub (make <TestSubClass>)))
    (set! (sub-param sub) "changed")
    (set! (test-param sub) 150)
    (list (test-param sub) (sub-param sub))))

(test-assert "subclass instances can be collected"
  (begin
    (do ((i 0 (1+ i))) ((= i 20)) (make <TestSubClass>))
    (do ((i 0 (1+ i))) ((= i 5)) (gc))
    #t))

(if (false-if-exception (require "Gio" "2.0"))
    (begin
      (load-by-name "Gio" "ListModel")
      (load-by-name "Gio" "ListStore")
      (load-by-name "Gio" "SimpleAction")
      (load-by-name "Gio" "Action")

      (let ((store (list-store:new (get-gtype <GSimpleAction>)))
            (action (simple-action:new "one" #f))
            (other (simple-action:new "two" #f)))
        (list-store:append store action)
        (list-store:append store other)
        (test-assert "wrappers of the same object are equal?"
          (let ((a (list-model:get-item store 0))
                (b (list-model:get-item store 0)))
            (and (equal? a b) (equal? a action))))
        (test-assert "wrappers of different objects are not equal?"
          (not (equal? (list-model:get-item store 0)
                       (list-model:get-item store 1)))))

      (test-equal "an array of objects to C"
        '(3 "b" 2)
        (let ((store (list-store:new (get-gtype <GSimpleAction>)))
              (b (simple-action:new "b" #f)))
          (list-store:splice store 0 0 (vector (simple-action:new "a" #f) b
                                               (simple-action:new "c" #f)))
          (let ((refs (object:ref-count b)))
            (list (list-model:get-n-items store)
                  (action:get-name (list-model:get-item store 1))
                  refs))))

      (test-assert "interface"
        (begin
          ;; Test that Applications are ActionMaps, which they should be
          (load-by-name "Gio" "ActionMap")
          (load-by-name "Gio" "Application")
          (memq <GActionMap> (class-precedence-list <GApplication>)))))
    (begin
      (test-skip 4)
      (test-assert "interface" #f)))

(test-error "a type name that is taken"
  #t
  (register-type "TestClass" <GObject>))

(test-error "a type name that is too short"
  #t
  (register-type "Ab" <GObject>))

(test-error "a type name with a space"
  #t
  (register-type "Test Space" <GObject>))

(test-assert "a type name with the characters GLib allows"
  (register-type "_Test-Name+2" <GObject>))

;;; Property flags

(define construct-param
  (param-spec-int "construct-param" "construct-param" "Set only when made"
                  0 100 1 (list->param-flags '(readwrite construct-only))))

(define <TestConstruct>
  (register-type "TestConstruct" <GObject> (list construct-param) '()))

(test-equal "a construct-only property, set when made"
  7
  (construct-param (make <TestConstruct> #:construct-param 7)))

(test-error "a construct-only property, set after"
  #t
  (set! (construct-param (make <TestConstruct>)) 7))

(test-equal "a construct-only property keeps its value"
  7
  (let ((obj (make <TestConstruct> #:construct-param 7)))
    (false-if-exception (set! (construct-param obj) 8))
    (construct-param obj)))

(define read-only-param
  (param-spec-int "read-only-param" "read-only-param" "Read only"
                  0 100 1 (list->param-flags '(readable))))

(define <TestReadOnly>
  (register-type "TestReadOnly" <GObject> (list read-only-param) '()))

(test-error "make with a read-only property"
  #t
  (make <TestReadOnly> #:read-only-param 7))

(define unichar-param
  (param-spec-unichar "unichar-param" "unichar-param" "A character" #\a
                      (list->param-flags '(readwrite))))

(define <TestUnichar>
  (register-type "TestUnichar" <GObject> (list unichar-param) '()))

(test-equal "a unichar property is a character"
  '(#\a #\x3bb #\b)
  (let ((obj (make <TestUnichar>)))
    (list (unichar-param obj)
          (begin (set! (unichar-param obj) #\x3bb) (unichar-param obj))
          (unichar-param (make <TestUnichar> #:unichar-param #\b)))))

(test-equal "a param spec as an argument"
  "test-param"
  (let ((obj (make <TestClass>))
        (seen #f))
    (connect obj notify (lambda (o spec) (set! seen (param-spec:get-name spec))))
    (object:notify-by-pspec obj test-param)
    seen))

(test-error "something else for a param spec"
  #t
  (object:notify-by-pspec (make <TestClass>) "test-param"))

(test-error "make an abstract class"
  'misc-error
  (make <GTypeModule>))

;;; set-properties!

(define left-spec (param-spec-int "left" "left" "Left" 0 10 0
                                  (list->param-flags '(readwrite))))
(define right-spec (param-spec-int "right" "right" "Right" 0 10 0
                                   (list->param-flags '(readwrite))))
(define <OopPair> (register-type "OopPair" <GObject> (list left-spec right-spec)))

(define (pair-values pair)
  (list (left-spec pair) (right-spec pair)))

(test-equal "set several properties"
  '(3 4)
  (let ((pair (make <OopPair>)))
    (set-properties! pair #:left 3 #:right 4)
    (pair-values pair)))

(test-equal "a property that fails sets none"
  '(out-of-range (0 0))
  (let ((pair (make <OopPair>)))
    (list (catch #t (lambda () (set-properties! pair #:left 3 #:right 11) 'no-error)
            (lambda (key . args) key))
          (pair-values pair))))

(test-equal "notifications come once all are set"
  '((3 4) (3 4))
  (let ((pair (make <OopPair>))
        (seen '()))
    (connect pair notify (lambda (self pspec)
                           (set! seen (cons (pair-values self) seen))))
    (set-properties! pair #:left 3 #:right 4)
    seen))

;; A handler that returns nothing to C kept what it returned anyway: one
;; returning its object kept the object alive, and so the handler too.
(define count-spec (param-spec-int "count" "count" "A count" 0 10 0
                                   (list->param-flags '(readwrite))))
(define <OopCounted> (register-type "OopCounted" <GObject> (list count-spec)))

(test-assert "a handler's unused result doesn't keep its object"
  (let ((guardian (make-guardian)))
    (let ((object (make <OopCounted>)))
      (connect object notify (lambda (self pspec) self))
      (set! (count-spec object) 3)
      (guardian object))
    (let loop ((tries 0))
      (gc)
      (or (guardian)
          (and (< tries 50) (begin (usleep 20000) (loop (1+ tries))))))))

;;; #:class-init

(test-equal "class-init is called once, with the class"
  '(1 #t)
  (let* ((calls '())
         (type (register-type "OopClassInit" <GObject>
                              #:class-init (lambda (class) (set! calls (cons class calls))))))
    (make type)
    (make type)
    ;; A plain GObject's class struct, GObjectClass, isn't wrapped.
    (list (length calls) (pointer? (car calls)))))

(test-error "an error in class-init is raised by the make that set up the class"
  'misc-error
  (make (register-type "OopClassInitError" <GObject>
                       #:class-init (lambda (class) (error "class-init failed")))))

(test-equal "an error in class-init is raised by a make with properties"
  'misc-error
  (let ((type (register-type
               "OopClassInitErrorProperty" <GObject>
               (list (param-spec-int "count" "count" "A count" 0 10 0
                                     (list->param-flags '(readwrite))))
               #:class-init (lambda (class) (error "class-init failed")))))
    ;; test-error doesn't check the kind of error in every Guile.
    (catch #t
      (lambda () (make type #:count 3) 'no-error)
      (lambda (key . args) key))))

(test-error "class-init must be a procedure"
  'wrong-type-arg
  (register-type "OopClassInitNotProcedure" <GObject> #:class-init 'oops))

(test-end "oop")
