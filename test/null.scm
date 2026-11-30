;;; NULL pointers that C returns, or leaves in outputs, where the
;;; typelib doesn't say they may be NULL.  Like unset array outputs,
;;; containers are empty and strings ""; other values are #f.

(use-modules (gi) (gi types) (gi util)
             (oop goops)
             (srfi srfi-64))

(test-begin "null")

(use-typelibs (("Marshall" "1.0") #:renamer (protect* '(sizeof short int long size_t)))
              ("Extra" "1.0"))

(define-syntax-rule (values->list expr)
  (call-with-values (lambda () expr) list))

(test-equal "NULL boxed outputs, transfer none"
  ;; g_boxed_copy was called on them (a GLib critical), and the result
  ;; wrapped NULL.
  '((#f #f) (#f #f) (#f #f ""))
  (list (values->list (boxed-struct-out-uninitialized))
        (values->list (gvalue-out-uninitialized))
        (values->list (gerror-out-transfer-none-uninitialized))))

(test-equal "NULL boxed outputs, transfer full"
  ;; They became objects that wrapped NULL.
  '(#f #f "")
  (values->list (gerror-out-uninitialized)))

(test-equal "NULL param spec outputs"
  ;; They became objects that wrapped NULL.
  '(#f #f)
  (values->list (param-spec-out-uninitialized)))

(test-assert "NULL variants"
  ;; They became objects that wrapped NULL.
  (not (variant-return-null)))

(test-assert "NULL objects"
  ;; They raised an error, so the call's other results were lost.
  (not (object-return-null)))

(test-equal "NULL object outputs"
  '(#f #f)
  (values->list (object-out-null)))

(test-assert "NULL callbacks"
  ;; They became procedures that called address 0.
  (not (return-null-callback)))

(test-end "null")
