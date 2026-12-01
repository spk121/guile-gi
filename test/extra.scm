(use-modules (gi) (gi util) (gi types)
             (rnrs bytevectors)
             (oop goops)
             (srfi srfi-64)
             (ice-9 receive)
             (ice-9 weak-vector)
             (system foreign))

(use-typelibs ("GObject" "2.0")
              ("Extra" "1.0")
              (("GLib" "2.0")
               #:renamer (protect* '(test-equal test-assert test-skip format))))

(test-begin "extra")

(define n-functions 0)
(define n-callbacks 0)
(define n-c-callbacks 0)

(define have-hooks (or (> (string->number (major-version)) 3)
                       (and (= (string->number (major-version)) 3)
                            (> (string->number (minor-version)) 0))
                       (and (= (string->number (major-version)) 3)
                            (= (string->number (minor-version)) 0)
                            (>= (string->number (micro-version)) 7))))

(if (not have-hooks)
    (test-skip 3))

(test-assert "bind %before-function-hook"
  (begin
    (add-hook! %before-function-hook
               (lambda (fn args)
                 (set! n-functions (1+ n-functions))))))

(test-assert "bind %before-callback-hook"
  (begin
    (add-hook! %before-callback-hook
               (lambda (cb proc args)
                 (set! n-callbacks (1+ n-callbacks))))))

(test-assert "bind %before-c-callback-hook"
  (begin
    (add-hook! %before-c-callback-hook
               (lambda (cb proc args)
                 (set! n-c-callbacks (1+ n-c-callbacks))))))

(test-assert "zero-terminated-uint8-array-input bytevector"
  (zero-terminated-uint8-array-input? #vu8(1 2 3)))

(test-assert "zero-terminated-int8-array-input bytevector"
  (zero-terminated-int8-array-input? #vu8(1 2 3)))

(test-assert "zero-terminated-int16-array-input"
  (zero-terminated-int16-array-input? #s16(1 2 3)))

(test-assert "zero-terminated-int16-array-input-full"
  (zero-terminated-int16-array-input-full? #s16(1 2 3)))

(test-equal "zero-terminated-int8-array-output-full"
  #s8(9 8 7 6 5 4 3 2 1)
  (zero-terminated-int8-array-output-full))

(test-equal "zero-terminated-int16-array-output-full"
  #s16(9 8 7 6 5 4 3 2 1)
  (zero-terminated-int16-array-output-full))

(test-expect-fail "callback-char")
(test-assert "callback-char"
  (call-callback-chars?
   (lambda (s8 u8 u32)
     (and (eqv? s8 #\a)
          (eqv? u8 #\b)
          (eqv? u32 #\c)))
   #\a #\b #\c))

(test-assert "callback-signed-ints"
  (call-callback-signed-ints?
   (lambda (s ss ls s8 s16 s32 s64)
     (and (= s -1)
          (= ss -2)
          (= ls -3)
          (= s8 -4)
          (= s16 -5)
          (= s32 -6)
          (= s64 -7)))
   -1 -2 -3 -4 -5 -6 -7))

(test-error "callback-signed-ints inputs out of range"
            #t
            (call-callback-signed-ints?
             (lambda (s ss ls s8 s16 s32 s64)
               (and (= s -1)
                    (= ss -2)
                    (= ls -3)
                    (= s8 -4)
                    (= s16 -5)
                    (= s32 -6)
                    (= s64 -7)))
             (expt 2 65) -2 -3 -4 -5 -6 -7))

(test-error "callback-signed-ints inputs wrong type"
            #t
            (call-callback-signed-ints?
             (lambda (s ss ls s8 s16 s32 s64)
               (and (= s -1)
                    (= ss -2)
                    (= ls -3)
                    (= s8 -4)
                    (= s16 -5)
                    (= s32 -6)
                    (= s64 -7)))
             'a 'b 'c 'd 'e 'f 'g))

(test-error "callback-signed-ints callback arity too low"
            #t
            (call-callback-signed-ints?
             (lambda (x)
               #t)
             -1 -2 -3 -4 -5 -6 -7))

(test-error "callback-signed-ints callback arity too high"
            #t
            (call-callback-signed-ints?
             (lambda (s ss ls s8 s16 s32 s64 s128)
               #t)
             -1 -2 -3 -4 -5 -6 -7))

(test-error "callback-signed-ints too few arguments"
            #t
            (call-callback-signed-ints?
             (lambda (s ss ls s8 s16 s32 s64)
               #t)
             -1))

(test-error "callback-signed-ints too many arguments"
            #t
            (call-callback-signed-ints?
             (lambda (s ss ls s8 s16 s32 s64)
               #t)
             -1 -2 -3 -4 -5 -6 -7 -8))

(test-assert "a boolean callback result that is unspecified is false"
  (not (call-callback-signed-ints?
        (lambda (s ss ls s8 s16 s32 s64)
          (when #f #t))
        -1 -2 -3 -4 -5 -6 -7)))

(test-equal "a boolean callback result may be any value"
  '(#t #t #f)
  (map (lambda (result)
         (call-callback-signed-ints? (lambda _ result) -1 -2 -3 -4 -5 -6 -7))
       (list 42 "yes" #f)))

(test-assert "callback-unsigned-ints"
  (call-callback-unsigned-ints?
   (lambda (u su lu u8 u16 u32 u64)
     (and (= u 1)
          (= su 2)
          (= lu 3)
          (= u8 4)
          (= u16 5)
          (= u32 6)
          (= u64 7)))
   1 2 3 4 5 6 7))

(test-error "callback-unsigned-ints arity too low"
            #t
            (call-callback-unsigned-ints?
             (lambda (u su lu u8 u16 u32) #t)
             1 2 3 4 5 6 7))

(test-error "callback-unsigned-ints arity too high"
            #t
            (call-callback-unsigned-ints?
             (lambda (u su lu u8 u16 u32 u64 u128) #t)
             1 2 3 4 5 6 7))

(test-error "callback-unsigned-ints out of range"
            #t
            (call-callback-unsigned-ints?
             (lambda (u su lu u8 u16 u32 u64) #t)
             #xFFFF #xFFFF #xFFFF #xFFFF #xFFFF #xFFFF #xFFFF))

(test-error "callback-unsigned-ints wrong type"
            #t
            (call-callback-unsigned-ints?
             (lambda (u su lu u8 u16 u32 u64) #t)
             1 2 3 #t "hello" 1.0 #\x))

(test-assert "callback-floats"
  (call-callback-floats?
   (lambda (f32 f64)
     (and (= f32 0.0)
          (= f64 1.0)))
   0.0 1.0))

(define (cb-strings utf8string localestring)
  (and (string=? utf8string "foo")
       (string=? localestring "bar")))

(test-assert "callback-const-strings-const"
  (call-callback-const-strings-const?
   cb-strings
   "foo" "bar"))

(test-assert "callback-const-strings"
  (call-callback-const-strings?
   cb-strings
   "foo" "bar"))

(test-assert "callback-strings"
  (call-callback-strings?
   cb-strings
   "foo" "bar"))

(test-assert "callback-pointers"
  (let* ((obj (make <GObject>))
         (ptr (bytevector->pointer (make-bytevector 8))))
    (define-method (cb-pointers (_obj <GObject>) _ptr)
      (and (equal? _ptr ptr)
           (equal? (slot-ref _obj 'value) (slot-ref obj 'value))))
    (call-callback-pointers? cb-pointers obj ptr)))

(test-equal "callback-out-signed-ints"
  (+ -1 -2 -3 -4 -5 -6 -7)
  ;; The call-callback-out-signed-ints procedure returns the sum of
  ;; the output values passed by the callback.
  (call-callback-out-signed-ints
   (lambda ()
     (values -1 -2 -3 -4 -5 -6 -7))))

(test-equal "callback-out-unsigned-ints"
  (+ 1 2 3 4)
  (call-callback-out-unsigned-ints
   (lambda ()
     (values 1 2 3 4))))

(test-error "callback-out-unsigned-ints too few output args"
            #t
            (call-callback-out-unsigned-ints
             (lambda ()
               (values 1 2 3))))

(test-expect-fail "callback-out-unsigned-ints too many output args")
(test-error "callback-out-unsigned-ints too many output args"
            #t
            (call-callback-out-unsigned-ints
             (lambda ()
               (values 1 2 3 4 5))))

(test-error "callback-out-unsigned-ints out of range"
            #t
            (call-callback-out-unsigned-ints
             (lambda ()
               (values #xFFFF #xFFFF #xFFFF #xFFFF))))

(test-error "callback-out-unsigned-ints wrong type"
            #t
            (call-callback-out-unsigned-ints
             (lambda ()
               (values #t "hello" 0.0 #\x))))

(test-equal "callback-out-floats"
  (+ 1.0 2.0)
  (call-callback-out-floats
   (lambda ()
     (values 1.0 2.0))))

(test-assert "callback-out-strings"
  (call-callback-out-strings?
   (lambda()
     (values "foo" "bar"))))

(test-expect-fail "call-callback-char-passthrough")
(test-equal "call-callback-char-passthrough"
  #\x
  (call-callback-char-passthrough
   (lambda (c)
     c)
   #\x))

(test-equal "call-callback-pointer-passthrough"
  "hello"
  (pointer->string
   (call-callback-pointer-passthrough
    (lambda (c)
      c)
    (string->pointer "hello"))))

(define registered-during-call #f)
(define pointer-during-call #f)

(define (cb-return-uints)
  (set! registered-during-call (is-registered-callback? cb-return-uints))
  (set! pointer-during-call (get-registered-callback-closure-pointer cb-return-uints))
  (values 1 2 3 4))

(test-assert "test that callbacks are registered"
  (begin
    (call-callback-out-unsigned-ints cb-return-uints)
    registered-during-call))

(test-assert "test that callbacks have closure pointers"
  (pointer? pointer-during-call))

(test-assert "a callback with call scope is freed when the call returns"
  (begin
    (call-callback-out-unsigned-ints cb-return-uints)
    (not (is-registered-callback? cb-return-uints))))

(test-assert "a callback with call scope is freed when the callback raises"
  (let ((proc (lambda () (error "failed"))))
    (catch #t
      (lambda () (call-callback-out-unsigned-ints proc))
      (lambda _ #t))
    (not (is-registered-callback? proc))))

(test-equal "a callback with call scope can be used again"
  '(10 10 10)
  (let ((proc (lambda () (values 1 2 3 4))))
    (map (lambda (i) (call-callback-out-unsigned-ints proc)) '(1 2 3))))

(test-assert "return a c callback"
  (let ((cb (return-callback)))
    (procedure? cb)))

;; This calls an introspected C function that returns a C callback,
;; and then executes that callback.  The callback is just an integer
;; passthrough.
(test-equal "call returned c callback"
  1
  ((return-callback) 1))

(test-error "call returned c callback with too few arguments"
            #t
            ((return-callback)))

(test-error "call returned c callback with too many arguments"
            #t
            ((return-callback) 1 2))

(test-error "call returned c callback with wrong type"
            #t
            ((return-callback) "hello"))

(if (not have-hooks)
    (test-skip 1))

(test-equal "hooks ran"
  '(45 32 4)
  (list n-functions
        n-callbacks
        n-c-callbacks))

(test-equal "skipped return value and out parameter are not returned"
  ;; extra_skip_out returns a (skip) boolean and has a (skip) out
  ;; parameter; only @kept is returned.
  '(42)
  (call-with-values (lambda () (skip-out 41)) list))

(test-assert "skipped owned values are still released"
  ;; Both are (transfer full) and (skip): converted, freed, not returned.
  (begin
    (do ((i 0 (1+ i))) ((= i 100)) (skip-owned))
    #t))

(test-assert "a function returning only a skipped boolean is not a predicate"
  (and (defined? 'skip-bool)
       (not (defined? 'skip-bool?))))

;; Structs that C lends to a callback: Scheme gets a copy, and what the
;; callback does to it is carried back to the caller's struct.

(test-equal "callback fills in a caller-allocated struct"
  '(7 42)
  (receive (index data)
      (call-callback-fill-cursor
       (lambda (cursor index)
         (cursor:set-index! cursor index)
         (cursor:set-data! cursor (make-pointer 42))
         #t)
       7)
    (list index (pointer-address data))))

(test-equal "callback fills in a caller-allocated struct and returns #f"
  -1
  (call-callback-fill-cursor (lambda (cursor index) #f) 7))

(test-equal "callback modifies a struct argument in place"
  6
  (call-callback-advance-cursor
   (lambda (cursor)
     (cursor:set-index! cursor (1+ (cursor:index cursor)))
     #t)
   5))

(test-equal "callback returns a boxed struct, transfer full"
  '(11 11)
  (let* ((kept #f)
         (index (call-callback-new-cursor
                 (lambda ()
                   (set! kept (make <ExtraCursor>))
                   (cursor:set-index! kept 11)
                   kept))))
    ;; C freed its copy; ours is intact.
    (gc)
    (list index (cursor:index kept))))

(test-equal "untyped pointer field"
  '(#f 99 #f)
  (let* ((cursor (make <ExtraCursor>))
         (before (cursor:data cursor)))
    (set! (cursor:data cursor) (make-pointer 99))
    (let ((address (pointer-address (cursor:data cursor))))
      (cursor:set-data! cursor #f)
      (list before address (cursor:data cursor)))))

(test-error "untyped pointer field, wrong type"
  #t
  (cursor:set-data! (make <ExtraCursor>) "string"))

;;; Callbacks that C keeps

(test-equal "a callback with async scope is kept until it is called"
  '(#t 6 #f)
  (let ((proc (lambda (x) (* 2 x))))
    (store-async-callback proc)
    (let* ((before (is-registered-callback? proc))
           (result (run-stored-callback 3)))
      (list before result (is-registered-callback? proc)))))

(test-assert "a callback with async scope is freed when it raises"
  (let ((proc (lambda (x) (error "failed"))))
    (store-async-callback proc)
    (catch #t (lambda () (run-stored-callback 3)) (lambda _ #t))
    (not (is-registered-callback? proc))))

(test-assert "a callback with async scope can be collected after its call"
  (let ((guardian (make-guardian)))
    (let ((proc (lambda (x) x)))
      (guardian proc)
      (store-async-callback proc))
    (run-stored-callback 0)
    (gc) (gc)
    (procedure? (guardian))))

(test-equal "callbacks with async scope survive collection"
  '(1 2 3)
  (map (lambda (i)
         (store-async-callback (lambda (x) (+ x i)))
         (gc)
         (run-stored-callback 0))
       '(1 2 3)))

(test-equal "a callback with forever scope is kept"
  '(9 #t)
  (let ((proc (lambda (x) (* 3 x))))
    (store-forever-callback proc)
    (let ((result (run-stored-callback 3)))
      (list result (is-registered-callback? proc)))))

(test-equal "a callback with notified scope is freed by its destroy notify"
  '(#t 10 #f #f)
  (let* ((data 'unset)
         (proc (lambda (x d) (set! data d) (* 5 x))))
    (store-notified-callback proc)
    (let* ((before (is-registered-callback? proc))
           (result (run-notified-callback 2)))
      (release-notified-callback)
      (list before result data (is-registered-callback? proc)))))

(test-equal "a callback with notified scope and no user data arguments"
  '(4 #f)
  (let ((proc (lambda (x d) x)))
    (store-notified-callback proc)
    (let ((result (run-notified-callback 4)))
      (release-notified-callback)
      (list result (is-registered-callback? proc)))))

(test-error "a callback's user data and destroy notify aren't arguments"
  #t
  (store-notified-callback (lambda (x d) x) #f #f))

(test-equal "callbacks that share a destroy notify that may not be NULL"
  '(#t #t 3 4 #f #f)
  (let ((first (lambda (x d) (+ x 1)))
        (second (lambda (x d) (+ x 2))))
    (store-two-notified-callbacks first second)
    (let* ((registered (list (is-registered-callback? first) (is-registered-callback? second)))
           (results (call-with-values (lambda () (run-two-notified-callbacks 2)) list)))
      (release-two-notified-callbacks)
      (append registered
              results
              (list (is-registered-callback? first) (is-registered-callback? second))))))

;;; GLib arrays lent to C

(test-equal "a GArray lent to C is freed"
  '(3 3)
  (let ((n (garray-watch-none #s32(1 2 3))))
    (list n (array-elements-cleared))))

(test-equal "a GPtrArray lent to C is freed"
  '(2 2)
  (let ((n (gptrarray-watch-none '("a" "b"))))
    (list n (array-elements-cleared))))

(test-equal "a GByteArray lent to C is freed"
  '(4 4)
  (let ((n (gbytearray-watch-none #vu8(1 2 3 4))))
    (list n (array-elements-cleared))))

;;; C arrays of objects

(test-equal "an array of objects lent to C"
  '(2 1)
  (let ((obj (make <GObject>)))
    (list (object-array-none-in (vector obj obj)) (object:ref-count obj))))

(test-equal "an array of objects given to C"
  '(2 1)
  (let ((obj (make <GObject>)))
    (list (object-array-full-in (vector obj obj)) (object:ref-count obj))))

(test-error "an array of objects with something else in it"
  'wrong-type-arg
  (object-array-none-in (vector (make <GObject>) "string")))

(define (object-ref-counts-after proc)
  (let ((obj (make <GObject>)))
    (list (proc (vector obj obj)) (object:ref-count obj))))

(test-equal "objects in a GArray with transfer full are referenced"
  '(2 1)
  (object-ref-counts-after garray-object-full-in))

(test-equal "objects in a GArray lent to C are not referenced"
  '(2 1)
  (object-ref-counts-after garray-object-none-in))

(test-equal "objects in a GArray with transfer container are not referenced"
  '(2 1)
  (object-ref-counts-after garray-object-container-in))

(test-equal "objects in a GPtrArray lent to C are not referenced"
  '(2 1)
  (object-ref-counts-after gptrarray-object-none-in))

(test-equal "objects in a GPtrArray with transfer container are not referenced"
  '(2 1)
  (object-ref-counts-after gptrarray-object-container-in))

(test-equal "objects in a GPtrArray with transfer full are referenced"
  '(2 1)
  (object-ref-counts-after gptrarray-object-full-in))

;;; Procedures for C callbacks

(test-assert "procedures for C callbacks are freed when collected"
  (let ((before (%c-callback-count)))
    (do ((i 0 (1+ i))) ((= i 1000))
      ((return-callback) i))
    ;; Finalizers run in their own thread after a collection, and the
    ;; collector is conservative, so some may survive.
    (let loop ((tries 0))
      (gc)
      (cond ((< (- (%c-callback-count) before) 500) #t)
            ((= tries 50) #f)
            (else (usleep 100000) (loop (1+ tries)))))))

(test-equal "a procedure for a C callback survives collection while used"
  '(1 2 3)
  (let ((cb (return-callback)))
    (map (lambda (i) (gc) (cb i)) '(1 2 3))))

(test-equal "a bytevector for an array C takes is copied"
  '(10 #vu8(1 2 3 4))
  (let* ((bv (u8-list->bytevector '(1 2 3 4)))
         (sum (uint8-array-container-in bv)))
    (list sum bv)))

;;; Arguments given to C before one that fails to convert

(define (fails thunk)
  (catch #t (lambda () (thunk) #f) (lambda _ #t)))

(test-equal "an object given to C is released when a later argument is wrong"
  '(#t 1 5 1)
  (let ((obj (make <GObject>)))
    (list (fails (lambda () (take-object-then-int obj (expt 2 40))))
          (object:ref-count obj)
          (take-object-then-int obj 5)
          (object:ref-count obj))))

(test-equal "a boxed copy given to C is freed when a later argument is wrong"
  '(#t 0 5 0)
  (let* ((c (counted:new 1))
         (before (counted-live)))
    (list (fails (lambda () (take-counted-then-int c (expt 2 40))))
          (- (counted-live) before)
          (take-counted-then-int c 5)
          (- (counted-live) before))))

(test-equal "a table given to C is freed when a later argument is wrong"
  '(#t 0)
  (let* ((c (counted:new 1))
         (h (make-hash-table))
         (before (counted-live)))
    (hash-set! h "x" c)
    (list (fails (lambda () (take-table-then-int h (expt 2 40))))
          (- (counted-live) before))))

(test-equal "an async callback is freed when a later argument is wrong"
  '(#t #f)
  (let ((proc (lambda (x) x)))
    (list (fails (lambda () (store-async-callback-then-int proc (expt 2 40))))
          (is-registered-callback? proc))))

(test-equal "an async callback is kept when the arguments are right"
  '(5 #t 3 #f)
  (let ((proc (lambda (x) x)))
    (let* ((n (store-async-callback-then-int proc 5))
           (registered (is-registered-callback? proc)))
      (list n registered (run-stored-callback 3) (is-registered-callback? proc)))))

;;; Scheme types implementing an interface with a property

(define <SchemeLabeled>
  (register-type "SchemeLabeled" <GObject> '() '() #:interfaces (list <ExtraLabeled>)))

(test-equal "an interface property of a Scheme type has its default"
  '("none" "none")
  (let ((obj (make <SchemeLabeled>)))
    (list (label obj) (labeled:get-label obj))))

(test-equal "an interface property of a Scheme type can be set"
  '("set" "set")
  (let ((obj (make <SchemeLabeled>)))
    (set! (label obj) "set")
    (list (label obj) (labeled:get-label obj))))

(test-equal "an interface property of a Scheme type can be set by make"
  "made"
  (labeled:get-label (make <SchemeLabeled> #:label "made")))

(test-equal "a Scheme type can define an interface property itself"
  '("own default" "x")
  (let* ((<Own> (register-type "SchemeLabeledOwn" <GObject>
                               (list (param-spec-string "label" "label" "its own label"
                                                        "own default"
                                                        (list->param-flags '(readwrite))))
                               '()
                               #:interfaces (list <ExtraLabeled>)))
         (obj (make <Own>))
         (before (labeled:get-label obj)))
    (set! (label obj) "x")
    (list before (labeled:get-label obj))))

(test-error "a property of another type"
  #t
  (let ((p (param-spec-string "label" "label" "a label" "x"
                              (list->param-flags '(readwrite)))))
    (register-type "SchemeLabeledOther" <GObject> (list p) '())
    (p (make <SchemeLabeled>))))

(test-equal "an array of objects from C"
  ;; The elements are borrowed, and an object has one wrapper, which
  ;; holds one reference.
  '(2 #t 1)
  (let* ((obj (make <GObject>))
         (objects (object-array-container-return obj)))
    (list (vector-length objects)
          (and (eq? (vector-ref objects 0) obj) (eq? (vector-ref objects 1) obj))
          (object:ref-count obj))))

;;; Signal handlers

(test-equal "a signal handler gets an array of strings"
  '(3 #("one" "two" "three"))
  (let ((emitter (emitter:new))
        (got #f))
    (connect emitter strings (lambda (self strings)
                               (set! got strings)
                               (vector-length strings)))
    (list (emitter:emit-strings emitter) got)))

(test-equal "a signal handler gets an array of objects"
  '(2 #t)
  (let ((emitter (emitter:new))
        (same #f))
    (connect emitter objects (lambda (self objects)
                               (set! same (and (equal? (vector-ref objects 0) self)
                                               (equal? (vector-ref objects 1) self)))
                               (vector-length objects)))
    (list (emitter:emit-objects emitter) same)))

(test-equal "a signal handler sets an output argument"
  7
  (let ((emitter (emitter:new)))
    (connect emitter out (lambda (self) (values #t 7)))
    (emitter:emit-out emitter)))

(test-assert "a disconnected signal handler is collected"
  (let ((emitter (emitter:new))
        (guardian (make-guardian)))
    (let ((handler (lambda (self) (values #t 1))))
      (guardian handler)
      (signal-handler-disconnect emitter (connect emitter out handler)))
    (gc) (gc)
    (procedure? (guardian))))

;; The emitters are released by finalizers, which run in their own
;; thread after a collection, and only then can the handlers be
;; collected.  If this fails, the log says how many of each were.
(define (collect-emitters-and-handlers)
  (let ((handlers (make-guardian))
        (emitters (make-guardian)))
    (do ((i 0 (1+ i))) ((= i 100))
      (let ((handler (lambda (self) (values #t i)))
            (emitter (emitter:new)))
        (handlers handler)
        (emitters emitter)
        (connect emitter out handler)))
    (define (drain guardian n)
      (if (guardian) (drain guardian (1+ n)) n))
    (let loop ((n-emitters 0) (n-handlers 0) (tries 0))
      (gc)
      (let ((n-emitters (drain emitters n-emitters))
            (n-handlers (drain handlers n-handlers)))
        (if (or (> n-handlers 50) (= tries 50))
            (list n-emitters n-handlers tries)
            (begin (usleep 20000) (loop n-emitters n-handlers (1+ tries))))))))

(test-assert "signal handlers are collected with their objects"
  (let ((result (collect-emitters-and-handlers)))
    (format #t "emitters collected, handlers collected, tries: ~a~%" result)
    (> (cadr result) 50)))

;; The collector releases objects both in its own thread and in the
;; thread that calls gc.  Only one thread at a time can own the main
;; context, and objects one thread queued while the other owned it were
;; released only by an idle source: never, without a main loop.  Each
;; round drops 100 emitters, and counts the handlers still connected.
(define (handlers-left-connected)
  (let ((handlers (make-weak-vector 100 #f)))
    (do ((i 0 (1+ i))) ((= i 100))
      (let ((handler (lambda (self) (values #t i))))
        (weak-vector-set! handlers i handler)
        (connect (emitter:new) out handler)))
    (do ((i 0 (1+ i))) ((= i 20))
      (gc))
    (define (count-connected)
      (let loop ((i 0) (n 0))
        (if (= i 100)
            n
            (let ((handler (weak-vector-ref handlers i)))
              (loop (1+ i)
                    (if (and handler (is-registered-callback? handler)) (1+ n) n))))))
    (let loop ((tries 0))
      (gc)
      (let ((n (count-connected)))
        (if (or (zero? n) (= tries 50))
            n
            (begin (usleep 20000) (loop (1+ tries))))))))

(test-equal "objects released by two threads at once are all released"
  (make-list 20 0)
  (map (lambda (round) (handlers-left-connected)) (iota 20)))

;; References taken and dropped in several threads at once cross from
;; one, the wrapper's toggle reference, to two and back, and their
;; toggle notifications may arrive out of order: the wrapper must still
;; be collectable afterwards.
(test-assert "a wrapper is collected after references race in threads"
  (let ((guardian (make-guardian)))
    (let ((object (make <GObject>)))
      (object-ref-unref-in-threads object 4 20000)
      (guardian object))
    (let loop ((tries 0))
      (gc)
      (or (guardian)
          (and (< tries 50) (begin (usleep 20000) (loop (1+ tries))))))))

;; Handlers of signals that have no introspection data, such as those
;; defined by register-type, were called, and released, without
;; entering Guile mode: in a thread of GLib's, the program crashed.
(define ping (make-signal #:name "ping" #:return-type G_TYPE_NONE))
(define <ExtraPinger> (register-type "ExtraPinger" <GObject> '() (list ping)))

(test-equal "a signal emitted in a thread of GLib's"
  1
  (let ((pinger (make <ExtraPinger>))
        (count 0))
    (connect pinger ping (lambda (self) (set! count (1+ count))))
    (emit-in-thread pinger "ping")
    count))

(test-equal "a signal handler disconnected in a thread of GLib's"
  0
  (let* ((pinger (make <ExtraPinger>))
         (count 0)
         (handler (connect pinger ping (lambda (self) (set! count (1+ count))))))
    (disconnect-in-thread pinger handler)
    (ping pinger)
    count))

;; A callback returning a single #f was taken to return FALSE, and its
;; output arguments weren't stored, though here #f is its only output.
(test-equal "a callback's only output is #f"
  '(#f #t)
  (list (call-boolean-out-callback? (lambda () #f))
        (call-boolean-out-callback? (lambda () #t))))

;; Arrays of GTypes, and of objects, boxed values and variants, took
;; only a vector, though other arrays also take a list.
(test-equal "an array of GTypes as a vector or a list"
  '(1 1)
  (list (count-object-types (vector G_TYPE_INT (get-gtype <GObject>)))
        (count-object-types (list G_TYPE_INT (get-gtype <GObject>)))))

;; A NULL string was "", unless the typelib said it may be NULL, though
;; NULL objects and boxed values are #f.
(test-equal "a NULL string not marked nullable is #f"
  #f
  (unmarked-null-string-return))

;; Memory that C gives Scheme and that Scheme doesn't free shows as
;; growth of the process: each call leaks 16 KiB, so 2000 calls leak
;; 32 MiB.
;; statm counts pages, whose size isn't 4 KiB everywhere.
(define page-size
  ((pointer->procedure (@ (system foreign) int) (dynamic-func "getpagesize" (dynamic-link)) '())))

(define (resident-size)
  (call-with-input-file "/proc/self/statm"
    (lambda (port) (read port) (* page-size (read port)))))

(define (leaks? thunk)
  (thunk)
  (gc)
  (let ((before (resident-size)))
    (do ((i 0 (1+ i))) ((= i 2000))
      (thunk)
      (when (zero? (modulo i 200)) (gc)))
    (gc)
    (> (- (resident-size) before) (* 16 1024 1024))))

(define have-statm? (file-exists? "/proc/self/statm"))

(unless have-statm? (test-skip 4))
(test-assert "a numeric array with transfer everything is freed"
  ;; It was taken as the vector's memory, which only memory from the
  ;; collector can be.
  (not (leaks? int-array-full-return)))

(test-assert "a numeric array with transfer container is freed"
  (not (leaks? int-array-container-return)))

(test-assert "a boolean array with transfer container is freed"
  (not (leaks? boolean-array-container-return)))

(test-assert "an empty array with transfer everything is freed"
  (not (leaks? empty-int-array-full-return)))

;; The objects in a GArray with transfer everything were converted as
;; borrowed, taking references of their own, and the array's were never
;; released.
(test-equal "a GArray of objects with transfer everything"
  1
  (let ((objects (object-garray-full-return)))
    (object:ref-count (vector-ref objects 0))))

;; What a callback returned with transfer none, which C borrows, was
;; converted without being kept: a string leaked on each call, and an
;; object could be collected while C used it.
(define malloc-in-use
  (let ((mallinfo2 (false-if-exception
                    (pointer->procedure (make-list 10 size_t)
                                        (dynamic-func "mallinfo2" (dynamic-link)) '()))))
    (and mallinfo2
         (lambda ()
           (list-ref (parse-c-struct (mallinfo2) (make-list 10 size_t)) 7)))))

(unless malloc-in-use (test-skip 1))
(test-assert "a string a callback returns with transfer none doesn't leak"
  (begin
    (call-string-return-callback (lambda () "a borrowed string") 10)
    (gc)
    (let ((before (malloc-in-use)))
      (call-string-return-callback (lambda () "a borrowed string") 5000)
      (gc)
      (< (- (malloc-in-use) before) (* 64 1024)))))

(unless malloc-in-use (test-skip 1))
(test-assert "an output set before a GError doesn't leak"
  ;; The outputs weren't converted when the function failed, so one it
  ;; had set was never released.
  (begin
    (false-if-exception (fail-after-output))
    (gc)
    (let ((before (malloc-in-use)))
      (do ((i 0 (1+ i))) ((= i 2000))
        (false-if-exception (fail-after-output)))
      (gc)
      (< (- (malloc-in-use) before) (* 1024 1024)))))

(unless malloc-in-use (test-skip 1))
(test-assert "emitting a signal with a value that can't be converted doesn't leak"
  ;; The array of the signal's values wasn't freed.
  (let ((object (make <GObject>))
        (notify-signal (make-signal #:name "notify")))
    (false-if-exception (notify-signal object 5))
    (gc)
    (let ((before (malloc-in-use)))
      (do ((i 0 (1+ i))) ((= i 5000))
        (false-if-exception (notify-signal object 5)))
      (gc)
      (< (- (malloc-in-use) before) (* 64 1024)))))

(test-assert "an object a callback returns with transfer none is kept"
  (object-return-callback-survives?
   (lambda () (make <GObject>))
   (lambda ()
     (do ((i 0 (1+ i))) ((= i 5))
       (gc)
       (usleep 10000)))))

(test-assert "#f for a variant that may be NULL"
  ;; It used to be passed, with a critical warning: make those fatal.
  (let ((old (log-set-always-fatal (list->log-level-flags '(level-critical)))))
    (let ((result (variant-nullable-in? #f)))
      (log-set-always-fatal old)
      result)))

(test-error "#f for a variant that may not be NULL"
  #t
  (variant-in? #f))

;;; GErrors

(define (error-data thunk)
  (catch 'misc-error
    (lambda () (thunk) 'no-error)
    (lambda (key subr message args data) data)))

(test-equal "a GError's domain and code"
  '(g-io-error-quark 3)
  (error-data (lambda () (fail-with-io-error? 3))))

(test-equal "a GError's message"
  "failed with 3"
  (catch 'misc-error
    (lambda () (fail-with-io-error? 3))
    (lambda (key subr message args data) (apply format #f message args))))

(test-equal "a Scheme error in a callback becomes a GError"
  '(#f "guile-gi-scheme-error" 0)
  (call-with-values
      (lambda () (call-throwing-callback (lambda () (error "failed"))))
    list))

(test-equal "a GError raised again in a callback keeps its domain and code"
  '(#f "g-io-error-quark" 3)
  (call-with-values
      (lambda ()
        (call-throwing-callback
         (lambda () (fail-with-io-error? 3))))
    list))

(test-equal "a callback that succeeds"
  '(#t #f 0)
  (call-with-values (lambda () (call-throwing-callback (lambda () #t))) list))

;;; Arrays of GTypes, param specs and fundamental instances

(test-equal "an array of GTypes from C"
  (list G_TYPE_INT <string> <GObject>)
  (vector->list (gtype-array-return)))

(define (int-spec name)
  (param-spec-int name name name 0 1 0 (list->param-flags '(readwrite))))

(test-equal "an array of param specs to C"
  "a b"
  (param-array-names (vector (int-spec "a") (int-spec "b"))))

(test-equal "a list of param specs to C"
  "a b"
  (param-array-names (list (int-spec "a") (int-spec "b"))))

(test-equal "an array of param specs from C"
  '("first" "second")
  (map param-spec:get-name (vector->list (param-array-return))))

(test-error "an array of param specs with something else in it"
  #t
  (param-array-names (vector (int-spec "a") "b")))

;;; Type checks of arguments that may be NULL

(define (with-fatal-criticals thunk)
  ;; A wrong argument used to be passed as NULL with a critical warning.
  (let ((old (log-set-always-fatal (list->log-level-flags '(level-critical)))))
    (dynamic-wind (const #t) thunk (lambda () (log-set-always-fatal old)))))

;; A value that isn't an object was peeked at as one first, which was a
;; critical, before it was found to be of the wrong type.
(test-equal "an object or param spec GValue set to a non-object"
  '(wrong-type-arg wrong-type-arg)
  (with-fatal-criticals
   (lambda ()
     (map (lambda (type)
            (catch #t
              (lambda () (let ((value (make <GValue>))) (set! (value type) 5)) 'no-error)
              (lambda (key . args) key)))
          (list G_TYPE_OBJECT (get-gtype <GParam>))))))

(test-equal "a nullable interface argument"
  '(#t #f)
  (list (nullable-labeled-in? #f) (nullable-labeled-in? (make <SchemeLabeled>))))

(test-error "a nullable interface argument of another type"
  'wrong-type-arg
  (with-fatal-criticals (lambda () (nullable-labeled-in? (make <GObject>)))))

(test-equal "a nullable boxed argument"
  '(-1 5)
  (list (nullable-counted-in #f) (nullable-counted-in (counted:new 5))))

(test-error "a nullable boxed argument of another type"
  'wrong-type-arg
  (with-fatal-criticals (lambda () (nullable-counted-in (make <GObject>)))))

(test-equal "an array of boxed values"
  3
  (counted-array-sum (vector (counted:new 1) (counted:new 2))))

(test-error "an array of boxed values with something else in it"
  'wrong-type-arg
  (with-fatal-criticals
   (lambda () (counted-array-sum (vector (counted:new 1) (make <GObject>))))))

;;; Callbacks returning interfaces and variants

;; What THUNK writes to the process's standard error, where guile-gi's
;; own warnings go, and what it returns.
(define (with-fd-2-captured thunk)
  (let* ((file (string-append (or (getenv "TMPDIR") "/tmp") "/guile-gi-stderr-"
                              (number->string (getpid))))
         (port (open-output-file file))
         (saved (dup 2)))
    (force-output (current-error-port))
    (dup2 (port->fdes port) 2)
    (let ((result (thunk)))
      (dup2 saved 2)
      (close-fdes saved)
      (close-port port)
      (let ((text (call-with-input-file file (@ (ice-9 textual-ports) get-string-all))))
        (delete-file file)
        (list result text)))))

(test-equal "a callback returns an interface"
  ;; It used to print a critical warning each time.
  '("made" "")
  (let ((obj (make <SchemeLabeled> #:label "made")))
    (with-fd-2-captured (lambda () (call-labeled-callback (lambda () obj))))))

(test-equal "a callback returns a variant"
  '(7 "")
  (let ((v (variant:new-int32 7)))
    (with-fd-2-captured (lambda () (call-variant-callback (lambda () v))))))

(test-end "extra")
