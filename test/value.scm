(use-modules (gi)
             (gi types)
             (gi repository) (srfi srfi-26)
             (srfi srfi-64) (oop goops)
             (ice-9 hash-table)
             (ice-9 receive)
             (system foreign))

(require "GLib" "2.0")
(load-by-name "GLib" "MainLoop")
(load-by-name "GLib" "Variant")
(load-by-name "GLib" "strv_get_type")
(load-by-name "GLib" "String")
(require "GObject" "2.0")
(require "Gio" "2.0")
(for-each (lambda (name) (load-by-name "Gio" name))
          '("InputStream" "MemoryInputStream" "FileType" "ApplicationFlags"
            "Application"))
(for-each (lambda (name) (load-by-name "GObject" name))
          '("ParamSpec" "param_spec_int" "ParamFlags" "type_from_name"))
(test-begin "value")

(define (value-passthrough type val)
  (let ((value (make <GValue>)))
    (set! (value type) val)
    (value)))

(test-equal "getset boolean"
  #t
  (value-passthrough G_TYPE_BOOLEAN #t))

(test-error "getset boolean wrong type"
  #t
  (value-passthrough G_TYPE_BOOLEAN 'foo))

(test-equal "getset char"
  42
  (value-passthrough G_TYPE_CHAR 42))

(test-error "getset char wrong type"
  #t
  (value-passthrough G_TYPE_CHAR 'foo))

(test-error "getset char out of range"
  #t
  (value-passthrough G_TYPE_CHAR (expt 2 9)))

(test-equal "getset uchar"
  42
  (value-passthrough G_TYPE_UCHAR 42))

(test-error "getset uchar wrong type"
  #t
  (value-passthrough G_TYPE_UCHAR 'foo))

(test-error "getset uchar out of range"
  #t
  (value-passthrough G_TYPE_UCHAR -1))

(test-equal "getset int"
  42
  (value-passthrough G_TYPE_INT 42))

(test-error "getset int wrong type"
  #t
  (value-passthrough G_TYPE_INT 'foo))

(test-error "getset int out of range"
  #t
  (value-passthrough G_TYPE_INT (expt 2 65)))

(test-equal "getset uint"
  42
  (value-passthrough G_TYPE_UINT 42))

(test-error "getset uint wrong type"
  #t
  (value-passthrough G_TYPE_UINT 'foo))

(test-error "getset uint out of range"
  #t
  (value-passthrough G_TYPE_UINT -1))

(test-equal "getset long"
  42
  (value-passthrough G_TYPE_LONG 42))

(test-error "getset long wrong type"
  #t
  (value-passthrough G_TYPE_LONG 'foo))

(test-error "getset long out of range"
  #t
  (value-passthrough G_TYPE_LONG (expt 2 65)))

(test-equal "getset ulong"
  42
  (value-passthrough G_TYPE_ULONG 42))

(test-error "getset ulong wrong type"
  #t
  (value-passthrough G_TYPE_ULONG 'foo))

(test-error "getset ulong out of range"
  #t
  (value-passthrough G_TYPE_ULONG -1))

(test-equal "getset int64"
  42
  (value-passthrough G_TYPE_INT64 42))

(test-error "getset int64 wrong type"
  #t
  (value-passthrough G_TYPE_INT64 'foo))

(test-error "getset int64 out of range"
  #t
  (value-passthrough G_TYPE_INT64 (expt 2 65)))

(test-equal "getset uint64"
  42
  (value-passthrough G_TYPE_UINT64 42))

(test-error "getset uint64 wrong type"
  #t
  (value-passthrough G_TYPE_UINT64 'foo))

(test-error "getset uint64 out of range"
  #t
  (value-passthrough G_TYPE_UINT64 -1))

(test-approximate "getset float"
  1234.5678
  (value-passthrough G_TYPE_FLOAT 1234.5678)
  0.0001)

(test-error "getset float wrong type"
  #t
  (value-passthrough G_TYPE_FLOAT 'foo))

(test-error "getset float out of range"
  #t
  (value-passthrough G_TYPE_FLOAT 1.0e40))

(test-equal "getset float infinities"
  '(+inf.0 -inf.0)
  (list (value-passthrough G_TYPE_FLOAT +inf.0)
        (value-passthrough G_TYPE_FLOAT -inf.0)))

;; An exact number too large for a double becomes an infinity when
;; converted, but isn't one.
(test-equal "getset float and double too large to be infinities"
  '(out-of-range out-of-range)
  (map (lambda (type)
         (catch #t (lambda () (value-passthrough type (expt 2 4096)) 'no-error)
           (lambda (key . args) key)))
       (list G_TYPE_FLOAT G_TYPE_DOUBLE)))

(test-assert "getset float NaN"
  (nan? (value-passthrough G_TYPE_FLOAT +nan.0)))

(test-approximate "getset double"
  1234.5678
  (value-passthrough G_TYPE_DOUBLE 1234.5678)
  0.0001)

(test-error "getset double wrong type"
  #t
  (value-passthrough G_TYPE_DOUBLE 'foo))

(test-equal "getset ASCII string"
  "hello"
  (value-passthrough <string> "hello"))

(test-equal "getset unicode string"
  "红掌拨清波"
  (value-passthrough <string> "红掌拨清波"))

(test-error "getset string wrong type"
  #t
  (value-passthrough <string> 'foo))

(test-equal "getset variant"
  ;; Variants weren't handled at all ("unhandled value type"), so e.g.
  ;; GAction state properties couldn't be set.
  5
  (variant:get-int32 (value-passthrough (get-gtype <GVariant>) (variant:new-int32 5))))

(test-assert "getset NULL variant"
  (not (value-passthrough (get-gtype <GVariant>) #f)))

(test-assert "getset value of an abstract type"
  ;; GValues of abstract types, such as GInputStream or GtkWidget, which
  ;; many properties have, were rejected.
  (is-a? (value-passthrough (get-gtype <GInputStream>) (memory-input-stream:new))
         <GMemoryInputStream>))

(test-equal "getset param spec"
  ;; GParamSpec is abstract, so its GValues were rejected.
  "count"
  (param-spec:get-name
   (value-passthrough (get-gtype <GParam>)
                      (param-spec-int "count" "Count" "A count" 0 10 0
                                      (list->param-flags '(readable))))))

(test-assert "getset NULL param spec"
  (not (value-passthrough (get-gtype <GParam>) #f)))

(test-equal "getset GType"
  ;; GType values are pointer types to GLib, so they were rejected, and
  ;; read back as pointers.
  (list G_TYPE_INT G_TYPE_STRING)
  (map (lambda (type)
         (let ((result (value-passthrough (type-from-name "GType") type)))
           (if (integer? result) result (get-gtype result))))
       (list G_TYPE_INT <string>)))

(test-equal "getset string array"
  ;; G_TYPE_STRV GValues rejected lists and vectors of strings, and read
  ;; back as an opaque object.
  '(#("a" "b") #("c") #())
  (list (value-passthrough (strv-get-type) #("a" "b"))
        (value-passthrough (strv-get-type) '("c"))
        (value-passthrough (strv-get-type) #())))

(test-assert "getset NULL string array"
  (not (value-passthrough (strv-get-type) #f)))

(test-error "getset string array of non-strings"
  #t
  (value-passthrough (strv-get-type) #(1 2)))

(test-equal "getset GString"
  ;; Setting a GString GValue was "unhandled".
  "abc"
  (value-passthrough (get-gtype <GString>) "abc"))

(test-equal "getset enum and flags as numbers"
  ;; Symbols and lists of symbols worked, but numbers were rejected.
  '(directory (is-service non-unique))
  (list (enum->symbol (value-passthrough (get-gtype <GFileType>) 2))
        (sort (flags->list (value-passthrough (get-gtype <GApplicationFlags>) 33))
              (lambda (a b) (string<? (symbol->string a) (symbol->string b))))))

;; A function's flags argument took a single symbol, but GValues, and so
;; properties, took only lists of symbols.
(test-equal "getset flags as a symbol"
  '(non-unique)
  (flags->list (value-passthrough (get-gtype <GApplicationFlags>) 'non-unique)))

(test-equal "a flags property set to a symbol"
  '(non-unique)
  (let ((app (make <GApplication> #:application-id "org.example.Flags")))
    (set! (application:flags app) 'non-unique)
    (flags->list (application:flags app))))

;; A flags <GValue> took any number, and raised out-of-range only when
;; it was read.
(test-equal "set flags with a number that has bits that aren't the flags'"
  'out-of-range
  (catch #t
    (lambda ()
      (let ((value (make <GValue>)))
        (set! (value (get-gtype <GApplicationFlags>)) (expt 2 30))
        'no-error))
    (lambda (key . args) key)))

(test-error "getset enum with a number that isn't one of its values"
  #t
  (value-passthrough (get-gtype <GFileType>) 1000))

(test-equal "getset char and uchar as characters"
  ;; Function arguments took characters, but these GValues didn't.
  '(65 233)
  (list (value-passthrough G_TYPE_CHAR #\A)
        (value-passthrough G_TYPE_UCHAR #\xe9)))

(test-error "getset char with a character out of range"
  #t
  (value-passthrough G_TYPE_CHAR #\xe9))

(test-equal "floating param specs"
  ;; A new param spec has a floating reference, which guile-gi took as
  ;; its own without sinking; reading the spec back out of a GValue then
  ;; sank it instead of taking another reference, so it was released
  ;; twice.
  '("count" "count")
  (let* ((pspec (param-spec-int "count" "Count" "A count" 0 10 0
                                (list->param-flags '(readable))))
         (copies (map (lambda (i) (value-passthrough (get-gtype <GParam>) pspec))
                      (iota 10))))
    (set! copies #f)
    (gc) (gc)
    (list (param-spec:get-name pspec)
          (param-spec:get-name (value-passthrough (get-gtype <GParam>) pspec)))))

(test-error "transform to a type that can't be a GValue"
  ;; It was passed to g_value_init (a GLib critical) and then
  ;; transformed to anyway.
  #t
  (let ((value (make <GValue>)))
    (set! (value G_TYPE_INT) 5)
    (transform value G_TYPE_NONE)))

(test-assert "getset NULL string"
  ;; #f, for NULL, was rejected, so e.g. a string property couldn't be
  ;; unset.  (Not test-equal, which passes when an expected #f is
  ;; instead an error.)
  (not (value-passthrough <string> #f)))

(let ((ptr (bytevector->pointer (u32vector 1 2 3))))
  (test-equal "getset pointer"
    ptr
    (value-passthrough G_TYPE_POINTER ptr)))

(define-class <Flags> (<GFlags>))
(class-slot-set! <Flags> 'obarray
                 (alist->hashq-table
                  '((alpha . 1)
                    (bravo . 2)
                    (charlie . 4)
                    (delta . 8)
                    (echo . 16))))
(define flags1 (list->flags <Flags> '(charlie delta)))

(test-expect-fail "getset flags")
(test-equal "getset flags"
  flags1

  (let ((value (make <GValue>)))
    (set! (value G_TYPE_FLAGS) flags1)
    (value)))


(test-error "getset flags wrong type"
  #t
  (value-passthrough G_TYPE_FLAGS 4))

(define-class <Enum> (<GEnum>))
(class-slot-set! <Enum> 'obarray
                 (alist->hashq-table
                  '((foxtrot . 1)
                    (golf . 2)
                    (hotel . 3)
                    (india . 4)
                    (juliette . 5))))
(define enum1 (symbol->enum <Enum> 'hotel))

(test-expect-fail "getset enum")
(test-equal "getset enum"
  enum1
  (value-passthrough G_TYPE_ENUM enum1))

(test-error "getset enum wrong type"
  #t
  (value-passthrough G_TYPE_ENUM flags1))

(test-assert "getset GLib object"
  (let* ((obj (make <GObject>))
         (obj2 (value-passthrough G_TYPE_OBJECT obj)))
    (eqv? obj obj2)))

(test-assert "get GLib object repeatedly, then collect"
  ;; Each read used to wrap the GValue's own reference, so collecting
  ;; the extra wrappers released the object more than once.
  (let ((obj (make <GObject>))
        (value (make <GValue>)))
    (set! (value G_TYPE_OBJECT) obj)
    (do ((i 0 (1+ i))) ((= i 5)) (value))
    (do ((i 0 (1+ i))) ((= i 5)) (gc))
    (is-a? (value) <GObject>)))

(test-equal "transform"
  "42"
  (let ((value (make <GValue>)))
    (set! (value G_TYPE_INT) 42)
    ((transform value <string>))))

(define (int->value i)
  (let ((v (make <GValue>)))
    (set! (v G_TYPE_INT) i)
    v))

(test-equal "simple-closure"
  42
  ((apply (procedure->closure *)
          G_TYPE_INT
          (map int->value '(21 2)))))

(test-equal "inout-closure"
  '(42 42 42)
  (map (cute <>)
       (call-with-values
           (lambda ()
             (apply (procedure->closure
                     (lambda (a b)
                       (let ((c (* a b)))
                         (values c c c)))
                     #*11)
                    (cons G_TYPE_INT #*11)
                    (map int->value '(21 2))))
         list)))

(test-assert "inout-closure outputs can be collected"
  ;; The output GValues used to share a single allocation that was
  ;; freed once per output.
  (begin
    (do ((n 0 (1+ n))) ((= n 50))
      (call-with-values
          (lambda ()
            (apply (procedure->closure
                    (lambda (a b)
                      (let ((c (* a b)))
                        (values c c c)))
                    #*11)
                   (cons G_TYPE_INT #*11)
                   (map int->value '(21 2))))
        list))
    (do ((i 0 (1+ i))) ((= i 5)) (gc))
    #t))

;;; GValues holding GValues, as in GtkDropTarget:value

(test-equal "getset nested GValue"
  42
  (let ((inner (make <GValue>)))
    (set! (inner G_TYPE_INT) 42)
    (value-passthrough (get-gtype <GValue>) inner)))

(test-assert "getset NULL nested GValue"
  ;; Used to dereference NULL.
  (not (value-passthrough (get-gtype <GValue>) #f)))

(test-assert "get uninitialized nested GValue"
  (not (value-passthrough (get-gtype <GValue>) (make <GValue>))))

(test-equal "set into a nested GValue copies it"
  '(7 1)
  (let ((outer (make <GValue>))
        (inner (make <GValue>)))
    (set! (inner G_TYPE_INT) 1)
    (set! (outer (get-gtype <GValue>)) inner)
    (set! (outer) 7)
    (list (outer) (inner))))

(test-end "value")
