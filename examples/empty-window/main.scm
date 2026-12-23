(use-modules (gi)
             (empty-window empty-app))

;; Release GObjects, such as widgets, in the thread that runs the
;; main loop (see "Releasing GObjects" in the manual).
(set-gobject-release-policy! 'main-context)

(use-typelibs ("Gio" "2.0"))

(define (main)
  (let ((app (empty-app-new)))
    (application:run app (command-line))))

(main)
