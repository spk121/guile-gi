;;; Enum and flags arguments may be given as symbols.

(use-modules (gi) (gi repository) (gi types) (gi util)
             (oop goops)
             (srfi srfi-64))

(test-begin "enum-arguments")

;; Before the rest of GLib is loaded: the class of GFileTest, which has
;; no GType, was missing when only the function was loaded, and so
;; symbols for it failed.
(require "GLib" "2.0")
(load-by-name "GLib" "file_test")

(test-equal "a flags argument of a type that isn't loaded, as a symbol"
  #t
  (file-test? "/" 'is-dir))

(use-typelibs (("GLib" "2.0") #:renamer (protect* '(test-equal test-assert test-skip format)))
              ("Gio" "2.0"))

(define (byte-order-after order)
  (let ((stream (data-input-stream:new (memory-input-stream:new))))
    (data-input-stream:set-byte-order stream order)
    (enum->symbol (data-input-stream:get-byte-order stream))))

;; GDataStreamByteOrder has a GType.
(test-equal "an enum argument as a symbol"
  'little-endian
  (byte-order-after 'little-endian))

(test-equal "an enum argument as an enum value"
  'little-endian
  (byte-order-after (symbol->enum <GDataStreamByteOrder> 'little-endian)))

(test-equal "an unknown symbol for an enum argument"
  'out-of-range
  (catch #t (lambda () (byte-order-after 'middle-endian) 'no-error)
    (lambda (key . args) key)))

(test-equal "an enum value of another enum"
  'wrong-type-arg
  (catch #t
    (lambda () (byte-order-after (symbol->enum <GFileType> 'directory)) 'no-error)
    (lambda (key . args) key)))

;; GFileQueryInfoFlags has a GType.
(test-equal "a flags argument as a symbol or a list of symbols"
  '(directory directory)
  (let ((root (file:new-for-path "/")))
    (map enum->symbol
         (list (file:query-file-type root 'nofollow-symlinks #f)
               (file:query-file-type root '(nofollow-symlinks) #f)))))

;; GDateMonth and GFileTest have no GType.
(test-equal "an enum argument without a GType as a symbol"
  'march
  (enum->symbol (date:get-month (date:new-dmy 15 'march 2000))))

(test-equal "a flags argument without a GType as a symbol or a list"
  '(#t #t #f)
  (list (file-test? "/" 'is-dir)
        (file-test? "/" '(exists is-regular))
        (file-test? "/" 'is-regular)))

;; Numbers, as properties and <GValue>s take them, were refused.
(test-equal "an enum argument as a number"
  '(big-endian little-endian)
  (list (byte-order-after 0) (byte-order-after 1)))

(test-equal "a number that isn't one of the enum's values"
  'out-of-range
  (catch #t (lambda () (byte-order-after 7) 'no-error)
    (lambda (key . args) key)))

(test-equal "a flags argument as a number"
  '(directory)
  (list (enum->symbol (file:query-file-type (file:new-for-path "/")
                                            (flags->number (list->flags <GFileQueryInfoFlags>
                                                                        '(nofollow-symlinks)))
                                            #f))))

;; Arrays of enums and flags took only enum and flags values, not the
;; symbols that a single argument takes.  GIMarshallingTests' functions
;; check the values they are given.
(define have-marshall? (false-if-exception (require "Marshall" "1.0")))
(when have-marshall?
  (for-each (lambda (name) (load-by-name "Marshall" name))
            '("array_enum_in" "array_flags_in")))
(unless have-marshall? (test-skip 3))

(test-assert "an array of enums as symbols"
  (begin (array-enum-in '(value1 value2 value3)) #t))

(test-assert "an array of flags as symbols, lists and numbers"
  (begin (array-flags-in (vector 'value1 '(value2) 4)) ; value3 is 4
         #t))

(test-equal "an array with a symbol that isn't the enum's"
  'out-of-range
  (catch #t (lambda () (array-enum-in '(value1 nonsense)) 'no-error)
    (lambda (key . args) key)))

(test-end "enum-arguments")
