;;; GVariants from and to Scheme values, by type string.

(use-modules (gi) (gi types) (gi util)
             (rnrs bytevectors)
             (srfi srfi-64))

(test-begin "variant")

(use-typelibs (("GLib" "2.0") #:renamer (protect* '(test-equal test-assert test-skip format))))

(define (round-trip type value)
  (variant->scheme (scheme->variant type value)))

(define (text type value)
  (variant:print (scheme->variant type value) #f))

(test-equal "basic types"
  '(#t -5 7 1099511627776 1.5 "hé" "/org/example" "a{sv}")
  (list (round-trip "b" #t) (round-trip "i" -5) (round-trip "u" 7)
        (round-trip "x" (expt 2 40)) (round-trip "d" 1.5) (round-trip "s" "hé")
        (round-trip "o" "/org/example") (round-trip "g" "a{sv}")))

(test-equal "the type is the one asked for"
  '("n" "t" "h")
  (map (lambda (type) (variant:get-type-string (scheme->variant type 1)))
       '("n" "t" "h")))

(test-equal "a tuple is a list"
  '("a" 1 #t)
  (round-trip "(sib)" '("a" 1 #t)))

(test-equal "an array is a list"
  '((1 2 3) ())
  (list (round-trip "ai" '(1 2 3)) (round-trip "as" '())))

(test-equal "a byte string is a bytevector"
  #vu8(1 2 3)
  (round-trip "ay" #vu8(1 2 3)))

(test-equal "a dictionary is an association list"
  '(("x" . 1) ("y" . 2))
  (round-trip "a{si}" '(("x" . 1) ("y" . 2))))

(test-equal "a maybe is #f or its value"
  '(#f "x")
  (list (round-trip "ms" #f) (round-trip "ms" "x")))

(test-equal "a variant holds a GVariant, and unpacks to its value"
  '("{'k': <3>}" (("k" . 3)))
  (let ((v (scheme->variant "a{sv}" `(("k" . ,(scheme->variant "i" 3))))))
    (list (variant:print v #f) (variant->scheme v))))

(define (error-key thunk)
  (catch #t (lambda () (thunk) 'no-error) (lambda (key . args) key)))

(test-equal "values of the wrong type"
  '(wrong-type-arg wrong-type-arg wrong-type-arg wrong-type-arg)
  (map error-key
       (list (lambda () (scheme->variant "i" "no"))
             (lambda () (scheme->variant "y" 256))
             (lambda () (scheme->variant "(si)" '("a")))
             (lambda () (scheme->variant "o" "not a path")))))

(test-equal "a type that isn't definite"
  'misc-error
  (error-key (lambda () (scheme->variant "a*" '()))))

;;; string->bytes, also in (gi types)

(test-equal "string->bytes holds the string in UTF-8"
  (string->utf8 "hé")
  (bytes:get-data (string->bytes "hé")))

(test-equal "string->bytes of an empty string"
  0
  (bytes:get-size (string->bytes "")))

(test-equal "string->bytes needs a string"
  'wrong-type-arg
  (error-key (lambda () (string->bytes 'symbol))))

(test-end "variant")
