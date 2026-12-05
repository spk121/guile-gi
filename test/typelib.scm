(use-modules (gi)
             (gi documentation)
             (gi repository)
             (srfi srfi-64))

(use-modules (oop goops) (ice-9 peg) (ice-9 textual-ports) (sxml simple) (sxml xpath) (srfi srfi-1))

(define %markdown-sample
  "Some text.\n\n# A heading\n\nMore text.\n\n```txt\n# a comment\n[group]\n```\n\nThe end.\n")

(test-begin "typelib")

(define %test-symbol '<GMainLoop>)
(define %test-lib '("GLib" "2.0"))

(test-assert "typelib->module"
  (let* ((module (apply typelib->module '(test typelib->module) %test-lib))
         (iface (module-public-interface module)))
    (module-defined? iface %test-symbol)))

(test-assert "use-typelibs"
  (begin
    (save-module-excursion
     (lambda ()
       (eval
        `(begin
           (define-module (test use-typelibs)
             #:use-module (gi))

           (use-typelibs ,%test-lib))
        (interaction-environment))))

    (let* ((module (resolve-module '(test use-typelibs)))
           (iface (resolve-interface '(test use-typelibs))))
      (and (not (module-defined? iface %test-symbol))
           (module-defined? module %test-symbol)))))

(define (gobject-documentation gir-xml)
  ;; GObject's documentation, from its typelib and GIR-XML.
  (let* ((%typelib (typelib "GObject" "2.0"))
         (%doc (parse %typelib '())))
    (close %typelib)
    (parse gir-xml %doc)))

(define (texinfo-of documentation . args)
  (with-output-to-string (lambda () (apply ->texinfo documentation args))))

;; Whether TEXT contains each of STRINGS, wherever lines are filled.
(define (contains? text . strings)
  (define (squeeze str)
    (string-join (string-tokenize str (char-set-complement char-set:whitespace)) " "))
  (let ((text (squeeze text)))
    (every (lambda (str) (string-contains text (squeeze str))) strings)))

(test-assert "documentation"
  (let ((%typelib (typelib "GObject" "2.0"))
        (%gir (false-if-exception (gir "GObject" "2.0")))
        (%doc '()))
    (set! %doc (parse %typelib %doc))
    (close %typelib)
    (when %gir
      (set! %doc (parse %gir %doc))
      (close %gir))
    (->guile-procedures.txt %doc)
    (let ((texi (texinfo-of %doc)))
      (and (string-prefix? "\\input texinfo" texi)
           (string-contains texi "@setfilename GObject.info")
           (string-contains texi "@node Object\n@section <GObject>")
           (string-contains texi "@printindex fn")))))

(test-equal "documentation markdown parses headings and fenced code"
  ;; A level-1 heading or a fenced block with '#' lines used to end the
  ;; parse, silently dropping the rest of the docstring.
  (string-length %markdown-sample)
  (peg:end (match-pattern (@@ (gi documentation) doc-string) %markdown-sample)))

(define %gir-header
  "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\">
<namespace name=\"GObject\">")
(define %gir-footer "</namespace></repository>")

(test-assert "documentation headings are Texinfo headings"
  ;; A heading in a type's description is a @subheading; one in a
  ;; procedure's, or a parameter's, a @subsubheading.
  (let ((texi (texinfo-of
               (gobject-documentation
                (string-append %gir-header "<class name=\"Object\">
<doc>The base object.\n\n# Overview heading\n\nOverview text.</doc>
<method name=\"notify\"><doc>Emits notify.\n\n## Details heading\n\nDetail text.</doc>
<parameters><parameter name=\"property_name\"><doc>The name.\n\n## Note heading\n\nNote text.</doc>
</parameter></parameters></method></class>" %gir-footer)))))
    (contains? texi
               "@subheading Overview heading\nOverview text."
               "@subsubheading Details heading\nDetail text."
               "@subsubheading Note heading\nNote text.")))

(test-assert "documentation markdown becomes Texinfo"
  (let ((texi (texinfo-of
               (gobject-documentation
                (string-append %gir-header "<class name=\"Object\">
<doc>Use `g_object_notify()`, a **strong** word, @self and %NULL.

- one item
- another item

```c
g_object_unref (obj);
```

See [the guide](https://example.org/guide) ![A picture](picture.png)</doc>
</class>" %gir-footer)))))
    (and (contains? texi
                    "@code{@ref{Object notify,,object:notify}}"
                    "@strong{strong}"
                    "@var{self} and @code{#f}"
                    "@itemize @bullet\n@item\none item\n\n@item\nanother item"
                    "@example\ng_object_unref (obj);\n@end example"
                    "@uref{https://example.org/guide,the guide}")
         (not (string-contains texi "picture")))))

(test-assert "documentation HTML becomes Texinfo"
  ;; GTK writes keys as <kbd>, libadwaita and GSK put pictures in
  ;; <picture>, and WebKit still writes DocBook.  The tags were shown
  ;; as they are, but not in code, nor text such as "<child>".
  (let ((texi (texinfo-of
               (gobject-documentation
                (string-append %gir-header "<class name=\"Object\">
<doc>Press &lt;kbd&gt;Ctrl&lt;/kbd&gt;+&lt;kbd&gt;F10&lt;/kbd&gt;, not `&lt;kbd&gt;`.

&lt;picture&gt;
  &lt;source srcset=\"dark.png\" media=\"(prefers-color-scheme: dark)\"&gt;
  &lt;img alt=\"A picture\" src=\"light.png\"&gt;
&lt;/picture&gt;

A &lt;child&gt; element:
&lt;itemizedlist&gt;
&lt;listitem&gt;&lt;para&gt;
one &lt;literal&gt;item&lt;/literal&gt;
&lt;/para&gt;&lt;/listitem&gt;
&lt;listitem&gt;&lt;para&gt;another &lt;emphasis&gt;item&lt;/emphasis&gt;&lt;/para&gt;&lt;/listitem&gt;
&lt;/itemizedlist&gt;</doc>
</class>" %gir-footer)))))
    (and (contains? texi
                    "Press @kbd{Ctrl}+@kbd{F10}, not @code{<kbd>}."
                    "A <child> element:"
                    "@itemize @bullet\n@item\none @code{item}\n\n@item\nanother @emph{item}\n\n@end itemize")
         (not (string-contains texi "picture"))
         (not (string-contains texi "para>")))))

(test-assert "documentation HTML keeps numbered lists and code"
  ;; Numbered DocBook lists were made bullets, and HTML in a program
  ;; listing, or after ``` inside a fenced code block, was changed.
  (let ((texi (texinfo-of
               (gobject-documentation
                (string-append %gir-header "<class name=\"Object\">
<doc>Steps:
&lt;orderedlist&gt;
&lt;listitem&gt;&lt;para&gt;first&lt;/para&gt;&lt;/listitem&gt;
&lt;listitem&gt;&lt;para&gt;second&lt;/para&gt;&lt;/listitem&gt;
&lt;/orderedlist&gt;

&lt;informalexample&gt;&lt;programlisting&gt;
puts (\"&lt;img&gt;\"); /* `tick` */
&lt;/programlisting&gt;&lt;/informalexample&gt;

```c
const char *fence = \"```\"; puts (\"&lt;img&gt;\");
```</doc>
</class>" %gir-footer)))))
    (contains? texi
               "@enumerate\n@item\nfirst\n@item\nsecond\n@end enumerate"
               "puts (\"<img>\"); /* `tick` */"
               "const char *fence = \"```\"; puts (\"<img>\");")))

(test-assert "documentation refers to other manuals"
  ;; A manual refers to whatever its links name, in other manuals too.
  (let* ((gobject (gobject-documentation (string-append %gir-header %gir-footer)))
         (glib (let ((%typelib (typelib "GLib" "2.0")))
                 (parse "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\">
<namespace name=\"GLib\"><record name=\"MainLoop\">
<doc>Not a [class@GObject.Object], nor a [class@Gio.Application].</doc>
</record></namespace></repository>"
                        (parse %typelib '()))))
         (links (append (documentation-links glib)
                        (documentation-links gobject)))
         (texi (texinfo-of glib #:links links)))
    (contains? texi
               "Not a @code{@ref{Object,,<GObject>,GObject}}"
               ;; Gio is not among the links.
               "nor a @code{")))

(test-equal "GIR files are read as UTF-8"
  ;; They were read in the locale's encoding, which garbled every
  ;; character that isn't ASCII, such as the quotes in "GtkWidget's".
  "UTF-8"
  (let ((port (gir "GLib" "2.0")))
    (let ((encoding (port-encoding port)))
      (close port)
      encoding)))

(test-assert "documentation labels each parameter by its role"
  ;; Every parameter was "Passed as" an argument, even those that are
  ;; returned or supplied by guile-gi.  @NAME is shown by the Scheme
  ;; name, and the return value is described.
  (let* ((%typelib (typelib "GLib" "2.0"))
         (doc (parse "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\">
<namespace name=\"GLib\">
<function name=\"idle_add\" c:identifier=\"g_idle_add\"><doc>Calls @function with @data.</doc>
<return-value><doc>the ID of the source</doc></return-value>
<parameters><parameter name=\"function\"><doc>function to call</doc></parameter>
<parameter name=\"data\"><doc>data to pass</doc></parameter></parameters></function>
<record name=\"MainLoop\"><method name=\"run\"><doc>Runs @loop.</doc>
<parameters><instance-parameter name=\"loop\"><doc>a loop</doc></instance-parameter></parameters>
</method></record></namespace></repository>"
                     (parse %typelib '())))
         (texi (texinfo-of doc)))
    (close %typelib)
    (contains? texi
               "Calls @var{function} with @var{data}."
               "@item priority\nPassed: a 32-bit integer.\n\n@item function\nPassed: a procedure.\n\nfunction to call"
               "@item %return\nReturned: an unsigned 32-bit integer.\n\nthe ID of the source"
               "@item notify\nNot passed: guile-gi supplies it."
               "@item data\nNot passed: guile-gi supplies it.\n\ndata to pass"
               "Runs @var{self}."
               "@item self\nPassed: a @code{@ref{MainLoop,,<GMainLoop>}}.\n\na loop")))

(define (gio-documentation gir-xml)
  (let* ((%typelib (typelib "Gio" "2.0"))
         (%doc (parse %typelib '())))
    (close %typelib)
    (parse gir-xml %doc)))

(define %gio-gir
  "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\"
 xmlns:glib=\"http://www.gtk.org/introspection/glib/1.0\">
<namespace name=\"Gio\">
<class name=\"Application\">
<property name=\"application-id\"><doc>The ID.</doc></property>
<glib:signal name=\"command-line\"><doc>Emitted for a command line.</doc></glib:signal>
<virtual-method name=\"activate\"><doc>Activates it.</doc></virtual-method>
</class>
<callback name=\"AsyncReadyCallback\" c:type=\"GAsyncReadyCallback\"><doc>Called when done.</doc></callback>
</namespace></repository>")

(test-assert "documentation of signals, overrides and callbacks"
  ;; How each procedure that C calls is called: a signal's handler, a
  ;; virtual function's override and a callback.  Signals were only
  ;; named, and neither overrides nor callbacks were documented.
  (when (false-if-exception (require "Gio" "2.0"))
    (let ((texi (texinfo-of (gio-documentation %gio-gir))))
      (contains? texi
                 "@deffn Signal application:command-line"
                 "Connect a handler with @code{(connect object application:command-line handler)}."
                 "It is called as @code{(handler self command-line) ⇒ %return}."
                 "Emitted for a command line."
                 "@deffn {Virtual method} application:do-activate implementor self"
                 "@code{#:vfuncs `((activate . ,procedure))}."
                 "The procedure is called as @code{(procedure self)}."
                 "@node AsyncReadyCallback\n@section GAsyncReadyCallback"
                 "A procedure given for it is called as @code{(procedure source-object res)}."
                 "it is also passed @var{data}, last."))))

(test-assert "documentation gives the types of values"
  ;; What Scheme values each property, argument and return value is,
  ;; as guile-gi converts them.  Nothing said so.
  (when (false-if-exception (require "Gio" "2.0"))
    (let ((texi (texinfo-of (gio-documentation "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\"
 xmlns:glib=\"http://www.gtk.org/introspection/glib/1.0\">
<namespace name=\"Gio\">
<class name=\"Application\">
<property name=\"application-id\"><doc>The ID.</doc></property>
<property name=\"flags\"><doc>The flags.</doc></property>
<method name=\"get_application_id\"><doc>Gets the ID.</doc></method>
<method name=\"set_flags\"><doc>Sets the flags.</doc></method>
<glib:signal name=\"command-line\"><doc>Emitted for a command line.</doc></glib:signal>
</class>
<class name=\"ListStore\"><method name=\"splice\"><doc>Splices.</doc></method></class>
</namespace></repository>"))))
      (contains? texi
                 ;; properties, read and set
                 "Its value is a string, or @code{#f}."
                 "Its value is a @code{@ref{ApplicationFlags,,<GApplicationFlags>}} (or, to set it, a list of its symbols, or one of them)."
                 ;; arguments, which C can take more of, and returns
                 "@item self\nPassed: a @code{@ref{Application,,<GApplication>}}."
                 "@item %return\nReturned: a string, or @code{#f}."
                 "@item flags\nPassed: a @code{@ref{ApplicationFlags,,<GApplicationFlags>}}, or a list of its symbols, or one of them."
                 "@item position\nPassed: an unsigned 32-bit integer."
                 "@item additions\nPassed: a list or vector, each a @code{<GObject>}."
                 ;; what C gives a signal handler, and takes back
                 "@item command-line\nPassed: a @code{@ref{ApplicationCommandLine,,<GApplicationCommandLine>}}."
                 "@item %return\nReturned: a 32-bit integer."))))

(test-assert "documentation gives what in/out values are passed and returned"
  ;; A list is passed for an array of strings, but a vector returned.
  ;; A GType is a class, or a number where it has none.  An enum
  ;; without a GType has the class that guile-gi names after its C type.
  (and (when (false-if-exception (require "Gio" "2.0"))
         (contains? (texinfo-of (gio-documentation %gio-gir))
                    "@deffn {Virtual method} application:do-local-command-line"
                    "@item arguments\nPassed: a list or vector, each a string.  Returned: a vector, each a string."))
       (contains? (texinfo-of (gobject-documentation (string-append %gir-header %gir-footer)))
                  "@item target-type\nPassed: a class, or a GType number.")
       (let ((xml (call-with-port (typelib "GLib" "2.0") get-string-all)))
         (and (string-contains xml "<bitfield name=\"FileTest\"><scheme><type name=\"&lt;%GFileTest&gt;\"")
              (string-contains xml "class=\"&lt;%GFileTest&gt;\" type=\"GLib.FileTest\"")
              (not (string-contains xml "%GLibFileTest"))))))

(test-assert "documentation describes a virtual method's implementor"
  ;; Its procedure takes the class whose implementation to call first,
  ;; which the parameters left out.
  (when (false-if-exception (require "Gio" "2.0"))
    (let ((texi (texinfo-of (gio-documentation "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\">
<namespace name=\"Gio\">
<class name=\"Application\"><virtual-method name=\"activate\"><doc>Activates it.</doc></virtual-method></class>
<interface name=\"Icon\"><virtual-method name=\"hash\"><doc>Hashes it.</doc></virtual-method></interface>
</namespace></repository>"))))
      (contains? texi
                 "@item implementor\nPassed: the class whose implementation to call: @code{@ref{Application,,<GApplication>}}, or a class that derives from it, or its GType number.\n\n@item self\nPassed: a @code{@ref{Application,,<GApplication>}}."
                 "@item implementor\nPassed: the class whose implementation to call: a class that implements @code{@ref{Icon,,<GIcon>}}, or its GType number."))))

(test-assert "guile-procedures.txt lists properties, signals and overrides"
  (when (false-if-exception (require "Gio" "2.0"))
    (let ((text (with-output-to-string
                  (lambda () (->guile-procedures.txt (gio-documentation %gio-gir))))))
      (contains? text
                 "- Property: (application:application-id self)"
                 "- Signal: application:command-line"
                 "Handler: (handler self command-line) => (%return)"
                 "- Procedure: (application:do-activate implementor self) => ()"
                 "Override: (procedure self) => ()"))))

(test-assert "documentation does not offer to override reserved virtual functions"
  ;; register-type refuses an override of GObject.Object's finalize,
  ;; and so on, which guile-gi relies on, so the documentation must not
  ;; say how to give one.  It did, for every virtual function.
  (let* ((doc (gobject-documentation
               (string-append %gir-header "<class name=\"Object\">
<virtual-method name=\"finalize\"><doc>Finalizes it.</doc></virtual-method>
<virtual-method name=\"notify\"><doc>Notifies it.</doc></virtual-method>
</class>" %gir-footer)))
         (texi (texinfo-of doc))
         (text (with-output-to-string (lambda () (->guile-procedures.txt doc)))))
    (and (contains? texi
                    "A new class cannot override it"
                    "@code{#:vfuncs `((notify . ,procedure))}")
         (not (string-contains texi "#:vfuncs `((finalize"))
         (contains? text "Override: not allowed; guile-gi relies on it"))))

(test-assert "documentation refers to the Guile-GI manual"
  (let ((doc (gobject-documentation (string-append %gir-header %gir-footer))))
    (and (contains? (texinfo-of doc #:guile-gi-manual "guile-gi")
                    "@ref{Top,,the Guile-GI manual,guile-gi}")
         (not (string-contains (texinfo-of doc) "the Guile-GI manual")))))

(test-equal "documentation merges the GIR's constructors"
  ;; The typelib gives a constructor as a <function>, but the GIR as a
  ;; <constructor>, so a constructor's documentation was dropped.
  '("Creates a new main loop.")
  (let* ((gir "<repository xmlns=\"http://www.gtk.org/introspection/core/1.0\">
<namespace name=\"GLib\"><record name=\"MainLoop\">
<constructor name=\"new\"><doc>Creates a new main loop.</doc></constructor>
</record></namespace></repository>")
         (%typelib (typelib "GLib" "2.0"))
         (%doc (parse gir (parse %typelib '()))))
    (close %typelib)
    ((sxpath '(namespace record function doc *text*)) %doc)))

(define (documented-procedure lib type long-name)
  ;; The <procedure> element %document emits for LONG-NAME.
  (let* ((xml (with-output-to-string
                (lambda () ((@@ (gi documentation) %document) (info lib type)))))
         (tree (xml->sxml (string-append "<r xmlns:c=\"urn:c\">" xml "</r>")
                          #:namespaces '((c . "urn:c")))))
    (or (find (lambda (proc)
                (equal? ((sxpath '(@ long-name *text*)) proc) (list long-name)))
              ((sxpath '(// procedure)) tree))
        (error "procedure is not documented" long-name))))

(define (documented-roles lib name)
  ;; What %document says each parameter of the function NAME is in the
  ;; Scheme procedure: (C-NAME KIND [PARENT]), then the return value's.
  (let* ((xml (with-output-to-string
                (lambda () ((@@ (gi documentation) %document) (info lib name)))))
         (tree (xml->sxml (string-append "<r xmlns:c=\"urn:c\">" xml "</r>")
                          #:namespaces '((c . "urn:c"))))
         (attr (lambda (node n)
                 (let ((v ((sxpath `(@ ,n *text*)) node))) (and (pair? v) (car v))))))
    (append
     (map (lambda (param)
            (let ((role (car ((sxpath '(role)) param))))
              (filter identity
                      (list (attr param 'name) (attr role 'kind) (attr role 'parent)))))
          ((sxpath '(// parameters parameter)) tree))
     (map (lambda (role) (list "%return" (attr role 'kind)))
          ((sxpath '(// return-value role)) tree)))))

(test-equal "documented roles of a callback's user data and destroy notify"
  ;; They used to be labelled "Passed as", like the arguments.
  '(("priority" "input") ("function" "input")
    ("data" "supplied") ("notify" "supplied")
    ("%return" "output"))
  (documented-roles "GLib" "idle_add"))

(test-equal "documented roles of outputs"
  '(("str" "input") ("len" "input")
    ("items_read" "output") ("items_written" "output")
    ("%return" "output"))
  (documented-roles "GLib" "utf8_to_utf16"))

(test-equal "documented roles of array lengths"
  ;; An array's length is given by guile-gi, or isn't returned.
  '((("data" "input") ("len" "length" "data") ("%return" "output"))
    (("text" "input") ("out_len" "length" "%return") ("%return" "output")))
  (list (documented-roles "GLib" "base64_encode")
        (documented-roles "GLib" "base64_decode")))

(test-equal "documented returns omit array-length outputs"
  ;; g_bytes_get_data's size output only sizes the returned array; the
  ;; procedure returns just the data, so the documentation must too.
  '("%return")
  ((sxpath '(return @ name *text*))
   (documented-procedure "GLib" "Bytes" "bytes:get-data")))

(test-equal "documented optional arguments"
  ;; The trailing nullable argument may be omitted.  (This needs a type
  ;; with a GType in every supported GLib: e.g. GBookmarkFile only has
  ;; one since GLib 2.76, and without one its methods are neither bound
  ;; nor documented.)
  '(("self" ()) ("key" ()) ("data" ("1")))
  (map (lambda (arg)
         (list (car ((sxpath '(@ name *text*)) arg))
               ((sxpath '(@ optional *text*)) arg)))
       ((sxpath '(argument))
        (documented-procedure "GObject" "Object" "object:set-data"))))

(test-assert "typelib->module without a version"
  ;; The version defaulted to #f, which require rejects.
  (module? (typelib->module '(test typelib->module no-version) "GLib")))

;; GValueArray has been deprecated since GLib 2.32.

(test-assert "infos leaves out what is deprecated"
  (begin
    (require "GObject" "2.0")
    (let ((current (length (infos "GObject")))
          (all (length (infos "GObject" #t)))
          (only (length (infos "GObject" 'only))))
      (and (positive? only) (= all (+ current only))))))

(test-equal "typelib->module leaves out what is deprecated"
  '(#t #f)
  (let ((module (typelib->module '(test typelib->module current) "GObject" "2.0")))
    (list (module-defined? module '<GBinding>)
          (module-defined? module '<GValueArray>))))

(test-equal "typelib->module #:deprecated?"
  '(#t #t)
  (let ((module (typelib->module '(test typelib->module deprecated) "GObject" "2.0"
                                 #:deprecated? #t)))
    (list (module-defined? module '<GBinding>)
          (module-defined? module '<GValueArray>))))

(test-assert "typelib->module #:deprecated? without a version"
  (module-defined? (typelib->module '(test typelib->module deprecated no-version) "GObject"
                                    #:deprecated? #t)
                   '<GValueArray>))

(test-equal "typelib->module #:deprecated? adds to a module"
  '(#f #t)
  (let* ((module (typelib->module '(test typelib->module added) "GObject" "2.0"))
         (before (module-defined? module '<GValueArray>)))
    (typelib->module module "GObject" "2.0" #:deprecated? #t)
    (list before (module-defined? (module-public-interface module) '<GValueArray>))))

(test-equal "use-typelibs #:deprecated?"
  '(#f #t #t)
  (begin
    (save-module-excursion
     (lambda ()
       (eval
        '(begin
           (define-module (test use-typelibs current)
             #:use-module (gi))
           (use-typelibs ("GObject" "2.0"))
           (define before (defined? '<GValueArray>)))
        (interaction-environment))
       ;; Separately, since the modules of typelibs are shared and
       ;; use-typelibs loads them when it is expanded.
       (eval
        '(begin
           (define-module (test use-typelibs deprecated)
             #:use-module (gi))
           ;; The other options still go to use-modules.
           (use-typelibs (("GObject" "2.0") #:deprecated? #t #:prefix gobject/)))
        (interaction-environment))))
    (let ((deprecated (resolve-module '(test use-typelibs deprecated))))
      (list (module-ref (resolve-module '(test use-typelibs current)) 'before)
            (module-defined? deprecated 'gobject/<GValueArray>)
            (module-defined? deprecated 'gobject/<GBinding>)))))

;; The documentation describes what the same option would bind.
(test-equal "documentation leaves out what is deprecated, unless asked"
  '(#f #t #t #t)
  (let ((documents?
         (lambda (name . options)
           (let* ((port (apply typelib "GObject" "2.0" options))
                  (text (with-output-to-string
                          (lambda () (->texinfo (parse port '()))))))
             (close port)
             (and (string-contains text name) #t)))))
    (list (documents? "value-array:append")
          (documents? "value-array:append" #:deprecated? #t)
          (documents? "binding:unbind")
          (documents? "binding:unbind" #:deprecated? #t))))

;; Short names that are syntax in Guile would take that syntax away from
;; whoever imports the typelib.  GSettings has a method called delay and
;; GDBusObjectManagerServer one called export.
(if (false-if-exception (require "Gio" "2.0"))
    (let* ((module (typelib->module '(test typelib->module syntax) "Gio" "2.0"))
           (interface (module-public-interface module)))
      (test-equal "methods named after syntax have no short name"
        '(#f #f)
        (map (lambda (name) (module-defined? interface name)) '(delay export)))

      (test-equal "methods named after syntax keep their long names"
        '(#t #t #t)
        (map (lambda (name) (module-defined? interface name))
             '(settings:delay
               dbus-object-manager-server:export
               dbus-interface-skeleton:export?)))

      (test-assert "other methods keep their short names"
        (module-defined? interface 'revert))

      (test-assert "load stays a generic function with the methods of typelibs"
        ;; (gi repository) makes load generic itself.
        (and (module-defined? interface 'loadable-icon:load)
             (is-a? (module-ref interface 'load) <generic>)))

      (test-equal "the syntax still works where the typelib is used"
        '(2 #t)
        (begin
          (save-module-excursion
           (lambda ()
             (eval
              '(begin
                 (define-module (test use-typelibs syntax)
                   #:use-module (gi))
                 (use-typelibs ("Gio" "2.0"))
                 (define results (list (begin 1 2) (promise? (delay 3)))))
              (interaction-environment))))
          (module-ref (resolve-module '(test use-typelibs syntax)) 'results)))

      (test-equal "documentation gives them under their long names"
        '(#t #f)
        (let* ((port (typelib "Gio" "2.0"))
               (text (with-output-to-string
                       (lambda () (->texinfo (parse port '()))))))
          (close port)
          ;; A method is listed under its short name if it has one.
          (list (and (string-contains text "@deffn Method settings:delay ") #t)
                (and (string-contains text "@deffnx Method delay ") #t)))))
    (test-skip 6))

(test-end "typelib")
