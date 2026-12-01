(use-modules (gi)
             (empty-window empty-app))

(use-typelibs ("Gio" "2.0"))

(define (main)
  (let ((app (empty-app-new)))
    (application:run app (command-line))))

(main)
