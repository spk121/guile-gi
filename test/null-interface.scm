;;; A NULL interface value that C returns where the typelib doesn't say
;;; it may be NULL.  Only the function is loaded, as in a program that
;;; uses load-by-name.

(use-modules (gi) (gi repository)
             (srfi srfi-64))

(test-begin "null-interface")

(require "Extra" "1.0")
(load-by-name "Extra" "interface_return_null")

(test-assert "NULL interfaces are #f"
  ;; They became objects that wrapped NULL.  (Use not rather than
  ;; equal?, which compares such objects by their pointers.)
  (not (interface-return-null)))

(test-end "null-interface")
