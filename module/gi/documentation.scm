;; Copyright (C), 2019 Michael L. Gran

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

(define-module (gi documentation)
  #:use-module (ice-9 curried-definitions)
  #:use-module (ice-9 optargs)
  #:use-module (ice-9 format)
  #:use-module (ice-9 peg)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 regex)
  #:use-module (oop goops)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-2)
  #:use-module (srfi srfi-26)
  #:use-module (sxml simple)
  #:use-module (sxml ssax)
  #:use-module (sxml transform)
  #:use-module (texinfo serialize)
  #:use-module ((sxml xpath) #:prefix xpath:)
  #:use-module (gi config)
  #:use-module (gi types)
  #:use-module ((gi repository) #:select (infos require))
  #:use-module ((gi girepository) #:prefix gir:)
  #:export (parse
            typelib gir
            ->guile-procedures.txt
            documentation-links
            ->texinfo))

(eval-when (expand load eval)
  (load-extension "libguile-gi" "gig_init_document"))

;;; XML Parsing

(define documentation-special-leaves
  '(doc scheme parameters return-value))

(define documentation-special-nodes
  (cdr '(%
         namespace
         ;; introspected types
         class record union interface enumeration bitfield
         function method virtual-method member property field
         signal callback)))

(define (documentation-special? sym)
  (or (member sym documentation-special-nodes)
      (member sym documentation-special-leaves)))

(define (documentation-leaf? path)
  (any (cute member <> path) documentation-special-leaves))

(define gi-namespaces
  '((c ."http://www.gtk.org/introspection/c/1.0")
    (core ."http://www.gtk.org/introspection/core/1.0")
    (glib . "http://www.gtk.org/introspection/glib/1.0")))

(define (car? pair)
  (and (pair? pair) (car pair)))

(define* (parse string-or-port #:optional (documentation '()))
  (letrec ((namespaces
            (map (lambda (el)
                   (cons* (car el) (car el) (ssax:uri-string->symbol (cdr el))))
                 gi-namespaces))
           (res-name->sxml
            (lambda (name)
              (cond
               ((symbol? name) name)
               ;; The typelib calls a constructor a function, so the
               ;; GIR's constructors must be functions too, to merge.
               ((equal? name '(core . constructor)) 'function)
               ((equal? name '(glib . signal)) 'signal)
               ((eq? (car name) 'core) (cdr name))
               (else (symbol-append (car name) ': (cdr name))))))

           (%existing
            (case-lambda
             ((elem-gi)
              (xpath:node-or
               (xpath:select-kids
                (xpath:node-typeof? (res-name->sxml elem-gi)))
               (xpath:node-self
                (xpath:node-typeof? (res-name->sxml elem-gi)))))
             ((elem-gi name)
              (compose
               (xpath:filter
                (compose
                 (xpath:select-kids (xpath:node-equal? `(name ,name)))
                 (xpath:select-kids (xpath:node-typeof? '@))))
               (%existing elem-gi)))))

           (parser
            (ssax:make-parser
             ;; the real work here lies in detecting existing items
             ;; and making them the new seed
             NEW-LEVEL-SEED
             (lambda (elem-gi attrs ns content seed)
               (let ((name (assq-ref attrs 'name))
                     (%path (or (assq-ref seed '%path) '()))
                     (existing '()))
                 ;; the *single* link to the already existing element
                 ;; documenting the same data
                 (set! existing
                       (cond
                        ((member (res-name->sxml elem-gi)
                                 '(parameters instance-parameter return-value))
                         ((%existing elem-gi) seed))
                        (name
                         ((%existing elem-gi name) seed))))

                 (cons*
                  ;; the current path in tags
                  (cons* '%path (res-name->sxml elem-gi) %path)
                  ;; link to the existing element
                  (cons '%existing (car? existing))
                  (cond
                   ((equal? (res-name->sxml elem-gi) 'namespace)
                    ;; we have to pull documentation directly here instead of having it as
                    ;; seed because of some oddities regarding the <repository> tag
                    (let ((existing-ns ((%existing elem-gi name) documentation)))
                      (if (pair? existing-ns)
                          ;; take the children of the element, remove its attrs
                          (cddar existing-ns)
                          '())))
                   (name
                    (if (pair? existing)
                        ;; take the children of the element, remove its attrs
                        (cddar existing)
                        '()))
                   (else
                    (if (pair? existing)
                        ;; take the children of the element
                        (cdar existing)
                        '()))))))

             FINISH-ELEMENT
             (lambda (elem-gi attributes namespaces parent-seed seed)
               (let ((path (assq-ref seed '%path))
                     (existing (assq-ref seed '%existing))
                     ;; collect strings and drop helper elements
                     (seed (filter (negate (lambda (elt)
                                             (member (car? elt) '(%path %existing))))
                                   (ssax:reverse-collect-str-drop-ws seed)))
                     (attrs
                      (attlist-fold (lambda (attr accum)
                                      (cons (list (res-name->sxml (car attr)) (cdr attr))
                                            accum))
                                    '() attributes)))
                 (let ((seed (if (documentation-leaf? path)
                                 seed
                                 (filter
                                  (compose documentation-special? car?)
                                  seed))))
                   (cond
                    ;; we've reached the top and are only interested in namespaces
                    ((equal? (res-name->sxml elem-gi) 'repository)
                     (cons (res-name->sxml elem-gi)
                           (filter
                            (lambda (head)
                              (eq? (car? head) 'namespace))
                            seed)))
                    ;; keep the XML structure, but delete the previously existing element
                    (else
                     (acons
                      (res-name->sxml elem-gi)
                      (if (null? attrs) seed (cons (cons '@ attrs) seed))
                      (delq existing parent-seed)))))))

             ;; the rest is taken from ssax:xml->sxml with minor changes
             CHAR-DATA-HANDLER
             (lambda (string1 string2 seed)
               (if (string-null? string2) (cons string1 seed)
                   (cons* string2 string1 seed)))

             DOCTYPE
             (lambda (port docname systemid internal-subset? seed)
               (when internal-subset? (ssax:skip-internal-dtd port))
               (values #f '() namespaces seed))

             UNDECL-ROOT
             (lambda (elem-gi seed)
               (values #f '() namespaces seed))

             PI
             ((*DEFAULT* .
                         (lambda (port pi-tag seed)
                           (cons
                            (list '*PI* pi-tag (ssax:read-pi-body-as-string port))
                            seed)))))))
    (parser (if (string? string-or-port) (open-input-string string-or-port) string-or-port)
            '())))

(define-method (%info (info <GIBaseInfo>))
  (let ((doc (with-output-to-string (lambda () (%document info)))))
    doc))

(define* (typelib lib #:optional version #:key (require? #t) (deprecated? #f))
  ;; require takes a version string or nothing; it doesn't accept #f.
  (when require?
    (if version
        (require lib version)
        (require lib)))
  (open-input-string
   (format #f "<repository><namespace name=~s>~a</namespace></repository>" lib
           ;; Like typelib->module, leave out what is deprecated unless
           ;; asked, so that the documentation matches the bindings.
           (string-join (map %info (infos lib (and deprecated? #t))) ""))))

(define (find-gir lib version)
  (or
   (find identity (map (lambda (path)
                         (let ((file (format #f "~a/~a-~a.gir" path lib version)))
                           (and (file-exists? file) file)))
                       (gir-search-path)))
   (scm-error 'misc-error "gir" "unable to find ~a-~a.gir in ~s"
              (list lib version (gir-search-path)) #f)))

(define (gir lib version)
  ;; GIR files are UTF-8, whatever the locale.
  (open-input-file (find-gir lib version) #:encoding "UTF-8"))

;;; (GTK flavoured) Markdown Parser

(define-peg-pattern inline-ws body (or " "))
(define-peg-pattern any-ws body (or inline-ws "\n"))
(define-peg-pattern wordsep body
  (or any-ws
      "-" "_" "/" "+" "*" "="
      "(" ")" "[" "]" "{" "}" "<" ">"
      "." ":" "," ";" "?" "!"))

(define-peg-pattern listing-language none
  (and "<!--"
       (* any-ws)
       "language=\"" (+ (and (not-followed-by "\"") peg-any)) "\""
       (* any-ws)
       "-->"))
(define-peg-pattern listing-body body
  (and  (? "\n")
        (*
         (and
          (* inline-ws)
          (not-followed-by "]|")
          (* (and (not-followed-by "\n") peg-any))
          "\n"))))
(define-peg-pattern listing all
  (and (ignore "|[")
       (? listing-language)
       listing-body
       (ignore (* inline-ws))
       (ignore "]|")))

;; gi-docgen style fenced code: ```lang ... ```
(define-peg-pattern fenced-body body
  (*
   (and
    (not-followed-by (and (* inline-ws) "```"))
    (* (and (not-followed-by "\n") peg-any))
    "\n")))
(define-peg-pattern fenced-listing all
  (and (ignore "```")
       (ignore (* (and (not-followed-by "\n") peg-any)))
       (ignore "\n")
       fenced-body
       (ignore (* inline-ws))
       (ignore "```")))

(define-peg-pattern word body
  (+ (and (not-followed-by wordsep) peg-any)))

(define-peg-pattern token body
  (+ (or (range #\A #\Z)
         (range #\a #\z)
         (range #\0 #\9)
         "_")))
(define-peg-pattern id body
  (+ (or (range #\a #\z)
         (range #\0 #\9)
         "_" "-")))

(define-peg-pattern code all
  (and (ignore "`") (+ (and (not-followed-by "`") peg-any)) (ignore "`")))
(define-peg-pattern function all (and token "()"))
(define-peg-pattern parameter all (and (ignore "@") token))
(define-peg-pattern constant all (and (ignore "%") token))
(define-peg-pattern symbol all (and (ignore "#") token (not-followed-by ":")))
(define-peg-pattern ref-type all token)
(define-peg-pattern ref-name all id)
(define-peg-pattern property all (and (ignore "#") ref-type (ignore ":") ref-name))
(define-peg-pattern signal all (and (ignore "#") ref-type (ignore "::") ref-name))

;; gi-docgen links, [kind@Namespace.Name], e.g. [class@Gtk.Widget],
;; [method@Gtk.Widget.show], [property@Gtk.Widget:visible] or
;; [signal@Gtk.Widget::destroy].
(define-peg-pattern link-kind all (+ (range #\a #\z)))
(define-peg-pattern link-target all
  (+ (or (range #\A #\Z) (range #\a #\z) (range #\0 #\9) "_" "." ":" "-")))
(define-peg-pattern docgen-link all
  (and (ignore "[") link-kind (ignore "@") link-target (ignore "]")))

;; Markdown links, [text](url).
(define-peg-pattern link-text all (+ (and (not-followed-by (or "]" "\n")) peg-any)))
(define-peg-pattern link-url all (+ (and (not-followed-by (or ")" any-ws)) peg-any)))
(define-peg-pattern md-image all
  (and (ignore "![") link-text (ignore "](") link-url (ignore ")")))
(define-peg-pattern md-link all
  (and (ignore "[") link-text (ignore "](") link-url (ignore ")")))

;; Keys, <kbd>F10</kbd>, as GTK's documentation writes them.
(define-peg-pattern kbd all
  (and (ignore "<kbd>") (+ (and (not-followed-by (or "</kbd>" "\n")) peg-any)) (ignore "</kbd>")))

(define-peg-pattern paragraph all
  (+
   (and
    (not-followed-by (or (and (+ "#") inline-ws) "\n"))
    (* inline-ws)
    (or
     listing
     fenced-listing
     (and
      (*
       (and
        (not-followed-by "\n")
        (or code docgen-link md-image md-link kbd
            function parameter constant
            symbol property signal
            word wordsep)))
      (? "\n"))))))

(define-peg-pattern anchor all
  (and (ignore (* "#"))
       (ignore (* inline-ws))
       (ignore "{#")
       (+ (and (not-followed-by "}") peg-any))
       (ignore "}")))

(define-peg-pattern title all
  (and (ignore (+ inline-ws))
       (+ (and (not-followed-by (or anchor "\n")) peg-any))
       (? anchor)))

(define-peg-pattern refsect2 all
  (and (ignore (+ "#")) title (ignore "\n")
       (* (or (ignore any-ws) paragraph))))

(define-peg-pattern doc-string body
  (+ (or (ignore any-ws) refsect2 paragraph)))

;;; Backends

(define %long-name
  (xpath:sxpath `(@ long-name *text*)))

(define %name
  (xpath:sxpath `(@ name *text*)))

(define %optional
  (xpath:sxpath `(@ optional *text*)))

;; The argument names of a procedure, with "#:optional" before the first
;; argument the procedure may be called without.
(define (%args node)
  (let loop ((args ((xpath:sxpath `(argument)) node))
             (optional? #f)
             (names '()))
    (if (null? args)
        (reverse names)
        (let* ((arg (car args))
               (name (car (%name arg)))
               (opt (and (not optional?) (not (null? (%optional arg))))))
          (loop (cdr args)
                (or optional? opt)
                (if opt
                    (cons* name "#:optional" names)
                    (cons name names)))))))

(define %returns
  (xpath:sxpath `(return @ name *text*)))

(define %doc
  (xpath:sxpath `(doc *text*)))

(define (->guile-procedures.txt xml)
  (letrec ((%scheme-kid
            (lambda (type kids)
              ((compose (xpath:select-kids (xpath:node-typeof? type))
                        (xpath:select-kids (xpath:node-typeof? 'scheme)))
               (cons '*root* kids))))
           ;; How a procedure that C calls, a <call>, is called.
           (call-line
            (lambda (label head call)
              (format #f "  ~a: ~a => ~a" label
                      (cons head (%args call))
                      (append-map %name ((xpath:sxpath '(return)) call)))))
           (procedure
            (lambda (tag . kids)
              (let* ((doc (%doc (cons tag kids)))
                     (scheme (%scheme-kid 'procedure kids))
                     (call (%scheme-kid 'call kids))
                     (args (%args scheme))
                     (returns (%returns scheme))
                     (long-name (%long-name scheme))
                     (name (%name scheme))
                     ;; A virtual function's override.
                     (override (cond
                                ((null? call) '())
                                ((pair? ((xpath:sxpath '(@ reserved)) (car call)))
                                 '("  Override: not allowed; guile-gi relies on it"))
                                (else
                                 (list (call-line "Override" 'procedure (car call)))))))
                (cond
                 ((null? scheme) '())
                 ((null? doc) '())
                 ((null? long-name)
                  (cons* 'procedure (car name)
                         (string-join
                          (cons (format #f "- Procedure: ~a => ~a"
                                        (cons (car name) args)
                                        returns)
                                override)
                          "\n")
                         doc))
                 (else
                  (cons* 'procedure (car long-name)
                         `(alias ,@name)
                         (format #f "- Method: ~a => ~a"
                                 (cons (car long-name) args)
                                 returns)
                         doc))))))
           (accessor
            (lambda (tag . kids)
              (let* ((doc (%doc (cons tag kids)))
                     (acc (%scheme-kid 'accessor kids))
                     (name (%long-name acc))
                     (writable? (equal? ((xpath:sxpath '(@ writable *text*)) acc) '("1")))
                     (construct-only? (equal? ((xpath:sxpath '(@ construct-only *text*))
                                               (cons tag kids))
                                              '("1"))))
                (if (or (null? acc) (null? doc) (null? name))
                    '()
                    (cons* 'procedure (car name)
                           (string-join
                            (cons (format #f "- Property: (~a self)" (car name))
                                  (cond
                                   (construct-only?
                                    (list (format #f "  Set with #:~a when the object is made"
                                                  (car ((xpath:sxpath '(@ name *text*))
                                                        (cons tag kids))))))
                                   (writable?
                                    (list (format #f "  Set with (set! (~a self) value)"
                                                  (car name))))
                                   (else '())))
                            "\n")
                           doc)))))
           (signal
            (lambda (tag . kids)
              (let* ((doc (%doc (cons tag kids)))
                     (value (%scheme-kid 'value kids))
                     (call (%scheme-kid 'call kids))
                     (long-name (%long-name value))
                     (name (if (null? long-name) (%name value) long-name)))
                (if (or (null? value) (null? call) (null? doc))
                    '()
                    (cons* 'procedure (car name)
                           (string-join
                            (list (format #f "- Signal: ~a" (car name))
                                  (format #f "  Connect with (connect object ~a handler)"
                                          (car name))
                                  (call-line "Handler" 'handler (car call)))
                            "\n")
                           doc)))))
           (assoc-cons!
            (lambda (alist key val)
              (assoc-set! alist key (cons val (or (assoc-ref alist key) '())))))

           (container
            (lambda (tag . kids)
              (filter (xpath:node-typeof? 'procedure) kids))))
    (pre-post-order
     xml
     `((repository . ,(lambda (tag . procedures)
                        (for-each
                         (lambda (proc)
                           (format #t "~c~a~%~%~a~%~%"
                                   #\page (car proc)
                                   (string-join (cdr proc) "\n")))
                         (sort
                          (apply append procedures)
                          (lambda (a b)
                            (string< (car a) (car b)))))))
       (namespace . ,(compose
                      (lambda (procedures)
                        (fold
                         (lambda (proc seed)
                           (let* ((name (cadr proc))
                                  (%doc (cddr proc))
                                  (alias (and (pair? (car %doc)) (car %doc)))
                                  (stx (if alias (cadr %doc) (car %doc)))
                                  (doc (if alias (caddr %doc) (cadr %doc))))
                             (assoc-cons!
                              (if alias
                                  (assoc-cons! seed (cadr alias) stx)
                                  seed)
                              name (string-join (list stx doc) "\n"))))
                         '() procedures))
                      (lambda (tag . kids)
                        (append-map
                         (lambda (kid)
                           (cond
                            ((null? kid) kid)
                            ((equal? 'procedure (car kid)) (list kid))
                            ((and (pair? (car kid))
                                  (equal? 'procedure (caar kid)))
                             kid)
                            (else '())))
                         kids))))

       (record . ,container)
       (class . ,container)
       (interface . ,container)
       (union . ,container)

       (method . ,procedure)
       (virtual-method . ,procedure)
       (function . ,procedure)
       (property . ,accessor)
       (signal . ,signal)

       (*text* . ,(lambda (tag txt) txt))
       (*default* . ,(lambda (tag . kids) (cons tag kids)))))))

;;; Texinfo

;; The Texinfo backend writes one manual per call, with a node for
;; each type, each of which has its procedures, accessors and so on.
;; Its nodes and anchors are named after the GIR's names, so that one
;; manual can refer to another knowing only what it refers to:
;;
;;   a type                 its name: "Widget"
;;   a function or method   its type's name and its name: "Widget show",
;;                          or for a function outside types, its name
;;   a virtual function     "Widget vfunc snapshot"
;;   a property             "Widget property visible"

(define (%attr node name)
  (let ((value ((xpath:sxpath `(@ ,name *text*)) node)))
    (and (pair? value) (car value))))

(define (%kids type node)
  (filter (lambda (kid) (and (pair? kid) (eq? (car kid) type)))
          (cdr node)))

(define (%kid type node)
  (let ((kids (%kids type node)))
    (and (pair? kids) (car kids))))

(define (dashes str)
  (string-map (lambda (c) (if (char=? c #\_) #\- c)) str))

(define %type-kinds
  '(class interface record union enumeration bitfield))

;; The chapters of a manual, in order: the kinds of types they hold,
;; and their titles.
(define %chapters
  '((class "Classes")
    (interface "Interfaces")
    (record "Structures")
    (union "Unions")
    (enumeration "Enumerations")
    (bitfield "Flags")))

(define %reserved-nodes
  (append (map cadr %chapters)
          '("Top" "Callbacks" "Functions" "Procedure Index" "Type Index")))

(define (type-node type)
  (let ((name (%attr type 'name)))
    (if (member name %reserved-nodes)
        (string-append name " type")
        name)))

;; The Scheme name of what NODE documents, from its <scheme> element.
(define (scheme-name node)
  (let ((scheme (%kid 'scheme node)))
    (and scheme
         (pair? (cdr scheme))
         (let ((binding (cadr scheme)))
           (or (%attr binding 'long-name)
               (%attr binding 'name))))))

(define (documented? node)
  (and (%kid 'scheme node) #t))

(define (documentation-links documentation)
  "Return a table of what @var{documentation} documents, for
@code{->texinfo}: where each type, procedure and so on is, and its Scheme
name.  A manual refers to whatever is in the table it is given, so
tables of several namespaces can be merged with @code{append} to make
manuals that refer to each other."
  (let ((links '()))
    (define (add! key manual node text)
      (set! links (acons key (list manual node text) links)))
    (for-each
     (lambda (ns)
       (let ((manual (%attr ns 'name)))
         (define (add-callable! prefix node-prefix fn)
           (let ((name (%attr fn 'name))
                 (text (scheme-name fn))
                 (c-id (%attr fn 'c:identifier)))
             (when (and name text)
               (let ((node (if node-prefix
                               (string-append node-prefix " " name)
                               name)))
                 (add! (string-append "func " prefix name) manual node text)
                 (when c-id
                   (add! (string-append "c " c-id) manual node text))))))
         (for-each
          (lambda (fn) (add-callable! (string-append manual ".") #f fn))
          (filter documented? (%kids 'function ns)))
         (for-each
          (lambda (type)
            (let* ((name (%attr type 'name))
                   (node (type-node type))
                   (text (scheme-name type))
                   (prefix (string-append manual "." name "."))
                   (c-type (or (%attr type 'c:type)
                               (%attr type 'glib:type-name))))
              (add! (string-append "type " manual "." name) manual node text)
              (when c-type
                (add! (string-append "c " c-type) manual node text))
              (for-each (cut add-callable! prefix node <>)
                        (filter documented?
                                (append (%kids 'method type)
                                        (%kids 'function type))))
              (for-each
               (lambda (vfunc)
                 (let ((anchor (string-append node " vfunc " (%attr vfunc 'name))))
                   (add! (string-append "vfunc " prefix (%attr vfunc 'name))
                         manual anchor (scheme-name vfunc))))
               (filter documented? (%kids 'virtual-method type)))
              (for-each
               (lambda (signal)
                 (let* ((signal-name (%attr signal 'name))
                        (anchor (string-append node " signal " signal-name))
                        (text (scheme-name signal)))
                   (add! (string-append "signal " manual "." name "::" signal-name)
                         manual anchor text)
                   (when c-type
                     (add! (string-append "c " c-type "::" signal-name)
                           manual anchor text))))
               (filter documented? (%kids 'signal type)))
              (for-each
               (lambda (prop)
                 (let ((prop-name (%attr prop 'name)))
                   (let ((anchor (string-append node " property " prop-name))
                         (text (scheme-name prop)))
                     (add! (string-append "property " manual "." name ":" prop-name)
                           manual anchor text)
                     (when c-type
                       (add! (string-append "c " c-type ":" prop-name)
                             manual anchor text)))))
               (filter documented? (%kids 'property type)))
              ;; Enumeration and flags members link to their type,
              ;; showing the symbol that stands for them.
              (for-each
               (lambda (member)
                 (let ((c-id (%attr member 'c:identifier))
                       (symbol (scheme-name member)))
                   (when (and c-id symbol)
                     (add! (string-append "c " c-id) manual node symbol))))
               (%kids 'member type))))
          (filter documented?
                  (append-map (cut %kids <> ns) %type-kinds)))
         (for-each
          (lambda (callback)
            (let ((name (%attr callback 'name))
                  (text (callback-title callback)))
              (add! (string-append "type " manual "." name) manual name text)
              (add! (string-append "callback " manual "." name) manual name text)
              (when (%attr callback 'c:type)
                (add! (string-append "c " (%attr callback 'c:type)) manual name text))))
          (filter documented? (%kids 'callback ns)))))
     ((xpath:sxpath '(namespace)) documentation))
    (reverse links)))

;; What a callback is called: its C type, which the library's
;; documentation uses, as it has no Scheme name.
(define (callback-title callback)
  (or (%attr callback 'c:type) (%attr callback 'name)))

;; How the procedure that CALL, a <call>, describes is called, as
;; "(HEAD ARGUMENT ...)", then what it returns.
(define (call-signature call head)
  (let ((returns (append-map %name ((xpath:sxpath '(return)) call))))
    (string-append
     "(" (string-join (cons head (%args call)) " ") ")"
     (if (null? returns) "" (string-append " ⇒ " (string-join returns " "))))))

;; A cross reference to KEY in LINKS, from the manual MANUAL, or, if
;; KEY is not in LINKS, FALLBACK as code.
(define (doc-link links manual key fallback)
  (match (assoc-ref links key)
    ((target node text)
     `(code (ref (% (node ,node)
                    (section ,text)
                    ,@(if (equal? target manual)
                          '()
                          `((info-file ,target)))))))
    (_ `(code ,fallback))))

;; What Guile-GI calls the type NAME of the namespace NS, if NS is
;; loaded, else "NS.NAME".  Types that are not GTypes have no
;; registered name, and are named with the namespace's C prefix.
(define (type-fallback ns name)
  (or (false-if-exception
       (let ((info (gir:find-by-name ns name)))
         (and info
              (let ((gtype (false-if-exception (gir:registered-type-info-get-type-name info))))
                (string-append "<"
                               (or gtype
                                   (string-append
                                    (car (string-split (gir:get-c-prefix ns) #\,))
                                    name))
                               ">")))))
      (string-append ns "." name)))

(define (type-ref links manual target)
  ;; TARGET is "Namespace.Name".
  (let ((i (string-index target #\.)))
    (doc-link links manual (string-append "type " target)
              (if i
                  (type-fallback (substring target 0 i) (substring target (1+ i)))
                  target))))

(define %docgen-kinds
  '(("class" . "type") ("iface" . "type") ("struct" . "type")
    ("enum" . "type") ("flags" . "type") ("error" . "type")
    ("union" . "type") ("type" . "type") ("alias" . "type")
    ("method" . "func") ("func" . "func") ("ctor" . "func")
    ("callback" . "type")
    ("vfunc" . "vfunc") ("property" . "property") ("signal" . "signal")))

;; A gi-docgen link: [KIND@TARGET].
(define (docgen-ref links manual kind target)
  (let ((group (assoc-ref %docgen-kinds kind)))
    (if (equal? group "type")
        (type-ref links manual target)
    (doc-link links manual
          (and group (string-append group " " target))
          ;; Signals have no node of their own yet, nor do constants;
          ;; anything unknown is shown as it is written.
          (cond
           ((equal? kind "signal")
            (let ((i (string-contains target "::")))
              (if i (string-append "\"" (substring target (+ i 2)) "\"") target)))
           (else target))))))

;; Text, with Markdown's **strong** and *emphasized* text marked up.
(define (emphasize str)
  (define (split str rx make rest)
    (let loop ((start 0) (out '()))
      (let ((m (regexp-exec rx str start)))
        (if m
            (loop (match:end m 0)
                  (cons* (make (match:substring m 2))
                         (match:substring m 1)
                         (append (reverse (rest (substring str start (match:start m 0))))
                                 out)))
            (reverse (append (reverse (rest (substring str start))) out))))))
  (split str (make-regexp "(^|[^*])\\*\\*([^* ][^*]*)\\*\\*")
         (lambda (s) `(strong ,s))
         (lambda (str)
           (split str (make-regexp "(^|[ (])\\*([^* ][^*]*[^* ]|[^* ])\\*")
                  (lambda (s) `(emph ,s))
                  list))))

(define (flatten-inline tree)
  (cond
   ((string? tree) (list tree))
   ((null? tree) '())
   ((symbol? (car tree)) (list tree))
   (else (append-map flatten-inline tree))))

(define (join-strings items)
  (let loop ((items items) (out '()))
    (cond
     ((null? items) (reverse out))
     ((and (string? (car items)) (pair? out) (string? (car out)))
      (loop (cdr items) (cons (string-append (car out) (car items)) (cdr out))))
     (else (loop (cdr items) (cons (car items) out))))))

(define (node-text node)
  (string-concatenate (filter string? (flatten-inline (cdr node)))))

;; The C names of the parameters of what is being documented, and
;; their Scheme names, by which @NAME in its docstring is shown.
(define %parameter-names (make-parameter '()))

;; One inline item of a docstring, as stexi.
(define (inline->stexi links manual item)
  (if (string? item)
      (emphasize item)
      (let ((text (node-text item)))
        (case (car item)
          ((code)
           (let ((name (if (string-suffix? "()" text)
                           (string-drop-right text 2)
                           text)))
             (list (doc-link links manual (string-append "c " name) text))))
          ((function)
           (list (doc-link links manual
                       (string-append "c " (string-drop-right text 2))
                       text)))
          ((parameter)
           `((var ,(or (assoc-ref (%parameter-names) text) (dashes text)))))
          ((constant)
           (cond
            ((equal? text "TRUE") '((code "#t")))
            ((member text '("FALSE" "NULL")) '((code "#f")))
            (else (list (doc-link links manual (string-append "c " text) text)))))
          ((symbol) (list (doc-link links manual (string-append "c " text) text)))
          ((property)
           (let ((type (node-text (assq 'ref-type (cdr item))))
                 (name (node-text (assq 'ref-name (cdr item)))))
             (list (doc-link links manual (string-append "c " type ":" name) name))))
          ((signal)
           (let ((type (node-text (assq 'ref-type (cdr item))))
                 (name (node-text (assq 'ref-name (cdr item)))))
             (list (doc-link links manual (string-append "c " type "::" name)
                             (string-append "\"" name "\"")))))
          ((docgen-link)
           (list (docgen-ref links manual
                              (node-text (assq 'link-kind (cdr item)))
                              (node-text (assq 'link-target (cdr item))))))
          ((kbd) `((kbd ,text)))
          ;; Pictures are the library's own, and elsewhere.
          ((md-image) '())
          ((md-link)
           (let ((url (node-text (assq 'link-url (cdr item))))
                 (text (node-text (assq 'link-text (cdr item)))))
             ;; A relative link is to the library's own documentation,
             ;; which is elsewhere.
             (if (string-index url #\:)
                 `((uref (% (url ,url) (title ,text))))
                 (emphasize text))))
          (else (list text))))))

(define %list-item (make-regexp "^ *([-*+]|[0-9]+\\.) +"))

;; A paragraph's inline items, as stexi blocks: paragraphs, and lists
;; where its lines start with "- " or "1. ".
(define (inline-blocks links manual items)
  (let* ((lines
          ;; split into lines at newlines
          (let loop ((items items) (line '()) (lines '()))
            (cond
             ((null? items) (reverse (cons (reverse line) lines)))
             ((and (string? (car items)) (string-index (car items) #\newline))
              => (lambda (i)
                   (let ((str (car items)))
                     (loop (cons (substring str (1+ i)) (cdr items))
                           '()
                           (cons (reverse (cons (substring str 0 i) line)) lines)))))
             (else (loop (cdr items) (cons (car items) line) lines)))))
         (lines (remove (lambda (line)
                          (every (lambda (x) (and (string? x) (string-null? (string-trim-both x))))
                                 line))
                        lines))
         (marker (lambda (line)
                   (and (pair? line) (string? (car line))
                        (regexp-exec %list-item (car line)))))
         (para (lambda (lines)
                 `(para ,@(append-map (cut inline->stexi links manual <>)
                                      (join-strings
                                       (append-map (lambda (line) (append line '(" ")))
                                                   lines)))))))
    ;; Gather lines into runs: (#f lines ...) for text, and
    ;; (marker lines ...) for each list item.
    (let loop ((lines lines) (runs '()))
      (if (null? lines)
          (let gather ((runs (reverse runs)) (out '()))
            (match runs
              (() (reverse out))
              (((#f . lines) . rest)
               (gather rest (cons (para lines) out)))
              (((m . _) . _)
               (let* ((numbered? (char-numeric? (string-ref (match:substring m 1) 0)))
                      (items (take-while car runs))
                      (rest (drop-while car runs)))
                 (gather rest
                         (cons `(,(if numbered? 'enumerate 'itemize)
                                 ,@(if numbered? '() '((% (formatter (bullet)))))
                                 ,@(map (lambda (run) `(item ,(para (cdr run))))
                                        items))
                               out))))))
          (let* ((line (car lines))
                 (m (marker line)))
            (cond
             (m
              (loop (cdr lines)
                    (cons (list m (cons (match:suffix m) (cdr line))) runs)))
             ((and (pair? runs) (car (car runs)))
              ;; a list item continues
              (loop (cdr lines)
                    (cons (append (car runs) (list line)) (cdr runs))))
             ((and (pair? runs) (not (car (car runs))))
              (loop (cdr lines)
                    (cons (append (car runs) (list line)) (cdr runs))))
             (else
              (loop (cdr lines) (cons (list #f line) runs)))))))))

;; A parsed docstring, as stexi blocks.  HEADING is the command for
;; its headings.
(define (markdown->stexi links manual tree heading)
  (define (paragraph kids)
    (let loop ((items (join-strings (flatten-inline kids))) (run '()) (out '()))
      (define (flush)
        (if (null? run)
            out
            (append (reverse (inline-blocks links manual (reverse run))) out)))
      (cond
       ((null? items) (reverse (flush)))
       ((and (pair? (car items)) (memq (caar items) '(listing fenced-listing)))
        (loop (cdr items) '()
              (cons `(example ,(string-trim-right (node-text (car items)) #\newline))
                    (flush))))
       (else (loop (cdr items) (cons (car items) run) out)))))
  (append-map
   (lambda (item)
     (cond
      ((string? item) '())
      ((eq? (car item) 'paragraph) (paragraph (cdr item)))
      ((memq (car item) '(listing fenced-listing)) (paragraph (list item)))
      ((eq? (car item) 'refsect2)
       (let ((title (assq 'title (cdr item))))
         (cons `(,heading
                 ,(string-trim-both
                   (string-concatenate
                    (filter string? (if title (cdr title) '())))))
               (markdown->stexi links manual
                                (flatten-blocks (delq title (cdr item)))
                                heading))))
      (else '())))
   (flatten-blocks tree)))

(define (flatten-blocks tree)
  (cond
   ((null? tree) '())
   ((string? tree) '())
   ((symbol? (car tree)) (list tree))
   (else (append-map flatten-blocks tree))))

;; STR, with the HTML that some libraries write in their Markdown made
;; Markdown, outside of code: pictures, which are the library's own and
;; elsewhere, are dropped, and the DocBook that older documentation
;; still has is made the Markdown it stands for.  <kbd> is left for the
;; parser.  Other text in angle brackets, such as "<child>", is text.
(define (html->markdown str)
  ;; Each of the pieces of STR that are not code, replaced by (PROC
  ;; PIECE).
  (define (outside-code proc str)
    (let loop ((start 0) (out '()))
      (let* ((next (lambda (open)
                     (let ((i (string-contains str open start)))
                       (and i (cons i open)))))
             (opening (fold (lambda (x best)
                              (if (and x (or (not best) (< (car x) (car best)))) x best))
                            #f
                            (list (next "```") (next "|[") (next "`")))))
        (if (not opening)
            (string-concatenate-reverse (cons (proc (substring str start)) out))
            (let* ((i (car opening))
                   (open (cdr opening))
                   (close (if (equal? open "|[") "]|" open))
                   (j (if (equal? open "```")
                          (closing-fence str (+ i 3))
                          (string-contains str close (+ i (string-length open)))))
                   (end (if j (+ j (string-length close)) (string-length str))))
              (loop end
                    (cons* (substring str i end)
                           (proc (substring str start i))
                           out)))))))
  ;; Where the ``` that closes a fenced code block from START is: at the
  ;; start of a line, after spaces, as the parser has it.
  (define (closing-fence str start)
    (let loop ((start start))
      (let ((j (string-contains str "```" start)))
        (and j
             (let ((line (string-rindex str #\newline start j)))
               (if (and line (string-every #\space str (1+ line) j))
                   j
                   (loop (+ j 3))))))))
  ;; STR, with each piece from OPEN up to and including CLOSE replaced
  ;; by (PROC TEXT), where TEXT is what is between them.
  (define (between str open close proc)
    (let loop ((start 0) (out '()))
      (let* ((i (string-contains str open start))
             (k (and i (string-index str #\> i)))
             (j (and k (string-contains str close k))))
        (if (not j)
            (string-concatenate-reverse (cons (substring str start) out))
            (loop (+ j (string-length close))
                  (cons* (proc (substring str (1+ k) j))
                         (substring str start i)
                         out))))))
  (define (rx-replace str rx proc)
    (regexp-substitute/global #f rx str 'pre proc 'post))
  (define (tag-replace str tags proc)
    (fold (lambda (tag str)
            (rx-replace str (string-append "<" tag "( [^>]*)?>([^<]*)</" tag ">")
                        (lambda (m) (proc tag (match:substring m 2)))))
          str tags))
  (define (blocks str)
    (let* ((str (between str "<picture" "</picture>" (const "")))
           (str (between str "<figure" "</figure>" (const "")))
           (str (rx-replace str "<(img|source)( [^>]*)?/?>" (const ""))))
      str))
  ;; A DocBook program listing is code, which the rest leaves as it is.
  (define (listings str)
    (between str "<programlisting" "</programlisting>"
             (lambda (code)
               (string-append "\n\n```\n"
                              (string-trim-both code #\newline)
                              "\n```\n\n"))))
  ;; The items of a DocBook list, each a line of its own that starts
  ;; with MARKER, with none between them.
  (define (list-items str marker)
    (let* ((str (rx-replace str "<listitem>[ \n]*<para>" (const "<listitem>")))
           (str (rx-replace str "</para>[ \n]*</listitem>" (const "</listitem>")))
           (str (rx-replace str "[ \n]*</listitem>[ \n]*" (const ""))))
      (rx-replace str "[ \n]*<listitem>[ \n]*" (const (string-append "\n" marker)))))
  (define (inline str)
    (let* ((str (tag-replace str '("literal" "code" "filename" "command" "envar"
                                   "type" "constant" "varname" "parameter"
                                   "structname" "structfield" "classname" "symbol")
                             (lambda (tag text) (string-append "`" text "`"))))
           (str (tag-replace str '("function")
                             (lambda (tag text)
                               (if (string-suffix? "()" text)
                                   text
                                   (string-append text "()")))))
           (str (tag-replace str '("emphasis") (lambda (tag text) (string-append "*" text "*"))))
           (str (tag-replace str '("quote") (lambda (tag text) (string-append "“" text "”"))))
           (str (rx-replace str "<ulink url=\"([^\"]*)\">([^<]*)</ulink>"
                            (lambda (m)
                              (string-append "[" (match:substring m 2) "]("
                                             (match:substring m 1) ")"))))
           (str (tag-replace str '("link") (lambda (tag text) text)))
           ;; Numbered lists, then the rest.
           (str (between str "<orderedlist" "</orderedlist>"
                         (lambda (items) (string-append "\n\n" (list-items items "1. ") "\n\n"))))
           (str (list-items str "- "))
           (str (rx-replace str "</?(para|note|informalexample|itemizedlist|orderedlist)>"
                            (const "\n\n"))))
      str))
  (if (string-index str #\<)
      (outside-code inline (outside-code blocks (listings str)))
      str))

(define (docstring->stexi links manual str heading)
  (if (string-null? (string-trim-both str))
      '()
      (let* ((str (html->markdown str))
             (match (match-pattern doc-string str)))
        (if match
            (append
             (markdown->stexi links manual (peg:tree match) heading)
             ;; match-pattern only needs to match a prefix; keep
             ;; whatever it couldn't parse rather than drop it.
             (let ((rest (string-trim-both (substring str (peg:end match)))))
               (if (string-null? rest) '() `((para ,rest)))))
            `((para ,str))))))

;; The arguments of a procedure, as a deffn shows them: optional
;; arguments in brackets, then what it returns.
(define (deffn-arguments procedure)
  (let* ((args (%args procedure))
         (opt (member "#:optional" args))
         (required (if opt (list-head args (- (length args) (length opt))) args))
         (optional (if opt (cdr opt) '()))
         (returns (append-map %name ((xpath:sxpath '(return)) procedure))))
    (string-join
     (append required
             (map (cut string-append "[" <> "]") optional)
             (if (null? returns) '() (cons "⇒" returns)))
     " ")))

;; What Scheme values VT, a <value-type>, is, as stexi inline items
;; that start with an article.  DIRECTION is in, for a value given to C,
;; out, for one that C gives, or both, for a property that is read and
;; set: what C takes can be more than what it gives.
(define* (value-type-text links manual vt direction #:optional nested?)
  (define (attr name) (%attr vt name))
  (define (kid) (%kid 'value-type vt))
  (define (class-ref)
    (let ((class (or (attr 'class) "an object"))
          (type (attr 'type)))
      (if type
          (doc-link links manual (string-append "type " type) class)
          `(code ,class))))
  (define (integer-name)
    (string-append (if (attr 'unsigned) "unsigned " "")
                   (or (attr 'bits) "") (if (attr 'bits) "-bit " "")
                   "integer"))
  (define (article str)
    (if (memv (string-ref str 0) '(#\a #\e #\i #\o #\u #\8))
        (string-append "an " str)
        (string-append "a " str)))
  ;; The SRFI-4 vector that an array of numbers is, as "s32", or #f.
  (define (uniform-tag elt)
    (and elt
         (match (%attr elt 'kind)
           ("integer" (and (%attr elt 'bits)
                           (string-append (if (%attr elt 'unsigned) "u" "s") (%attr elt 'bits))))
           ("char" (if (%attr elt 'unsigned) "u8" "s8"))
           ("real" (if (equal? (%attr elt 'bits) "32") "f32" "f64"))
           (_ #f))))
  ;; The elements of a container, without what else C takes for them,
  ;; but the symbols of an enum or flags, so that the text stays clear.
  (define (element vt)
    (value-type-text links manual vt direction #t))
  (define (each prefix elt)
    (if elt
        `(,prefix ", each " ,@(element elt))
        (list prefix)))
  (define (setting what)
    ;; What else C takes.
    (cond
     (nested? '())
     ((eq? direction 'in) `(", or " ,@what))
     ((eq? direction 'both) `(" (or, to set it, " ,@what ")"))
     (else '())))
  (define (symbols what)
    (if nested?
        (case direction
          ((in) `(" or " ,@what))
          (else '()))
        (setting what)))
  (let ((text
         (match (attr 'kind)
           ("boolean" '("a boolean"))
           ("char" `(,(article (integer-name* (attr 'unsigned) "8"))
                     ,@(setting '("a character"))))
           ("character" '("a character"))
           ("integer" (list (article (integer-name))))
           ("real" '("a real number"))
           ("string" '("a string"))
           ("filename" '("a file name, as a string"))
           ;; A GType is its class, where it has one, else its number.
           ("gtype" '("a class, or a GType number"))
           ("enum" `("a " ,(class-ref) ,@(symbols '("one of its symbols"))))
           ("flags" `("a " ,(class-ref)
                      ,@(symbols (if nested?
                                     '("a list of its symbols")
                                     '("a list of its symbols, or one of them")))))
           ("object" `("a " ,(class-ref)))
           ("pointer" `("a foreign pointer" ,@(setting '("a bytevector"))))
           ("procedure" '("a procedure"))
           ("bytevector" '("a bytevector"))
           ("any" '("any value"))
           ("list" (each "a list" (kid)))
           ("hash-table"
            (match (%kids 'value-type vt)
              ((key value)
               `("a hash table, each key "
                 ,@(element key)
                 " and each value "
                 ,@(element value)))
              (_ '("a hash table"))))
           ("array"
            (let* ((elt (kid))
                   (tag (uniform-tag elt))
                   (vector (cond
                            ((not tag) #f)
                            ((equal? tag "u8") "a bytevector")
                            (else (article (string-append tag "vector"))))))
              (cond
               ((and elt (equal? (%attr elt 'kind) "character")) '("a string"))
               ((and vector (eq? direction 'out)) (list vector))
               (vector `(,vector ,@(setting (each "a list or vector" elt))))
               ((eq? direction 'out) (each "a vector" elt))
               ((eq? direction 'in) (each "a list or vector" elt))
               (else `(,@(each "a vector" elt)
                       ,@(setting '("a list")))))))
           (_ '()))))
    (if (and (pair? text) (attr 'nullable) (not nested?))
        (append text '(", or " (code "#f")))
        text)))

(define (integer-name* unsigned bits)
  (string-append (if unsigned "unsigned " "") bits "-bit integer"))

(define* (->texinfo documentation #:key (links #f) (manual #f) (guile-gi-manual #f))
  "Display @var{documentation} as a Texinfo manual, with a node for each
type.  @var{manual} names the manual, by default after the first
namespace in @var{documentation}, so that other manuals can refer to
it.  @var{links}, from @code{documentation-links}, says what the manual
can refer to; by default, only what is in @var{documentation}.  If
@var{guile-gi-manual} is given, the name of Guile-GI's own manual, the
manual refers to it."
  (let* ((namespaces ((xpath:sxpath '(namespace)) documentation))
         (manual (or manual
                     (and (pair? namespaces) (%attr (car namespaces) 'name))
                     "guile-gi-typelib"))
         (links (or links (documentation-links documentation)))
         (ns-name (if (pair? namespaces) (%attr (car namespaces) 'name) manual))
         (title (string-append
                 "Guile-GI: "
                 (string-join
                  (map (lambda (ns)
                         (let ((version (%attr ns 'version)))
                           (if version
                               (string-append (%attr ns 'name) " " version)
                               (%attr ns 'name))))
                       namespaces)
                  ", ")))
         (doc (lambda (node heading)
                (docstring->stexi links manual
                                  (string-join (%doc node) "")
                                  heading))))

    ;; Anchors must be unique, but a few typelibs document two
    ;; functions under one name.
    (define anchors (make-hash-table))
    (define (unique-anchor anchor)
      (let loop ((n 1))
        (let ((name (if (= n 1) anchor (format #f "~a ~a" anchor n))))
          (if (hash-ref anchors name)
              (loop (1+ n))
              (begin (hash-set! anchors name #t) name)))))

    (define* (procedure category node anchor #:optional (extra '()))
      (let* ((scheme (%kid 'scheme node))
             (proc (and scheme (%kid 'procedure scheme))))
        (if (not proc)
            '()
            `((para (anchor (% (name ,(unique-anchor anchor)))))
              (deffn (% (category ,category)
                        (name ,(or (%attr proc 'long-name) (%attr proc 'name)))
                        (arguments ,(deffn-arguments proc)))
                ,@(if (%attr proc 'long-name)
                      `((deffnx (% (category ,category)
                                   (name ,(%attr proc 'name))
                                   (arguments ,(deffn-arguments proc)))))
                      '())
                ,@(parameterize ((%parameter-names (parameter-names node)))
                    (append (doc node 'subsubheading)
                            extra
                            (parameters node proc))))))))

    ;; How register-type's #:vfuncs overrides the virtual function
    ;; NODE documents.
    (define (override node)
      (let* ((scheme (%kid 'scheme node))
             (call (and scheme (%kid 'call scheme))))
        (cond
         ((not call) '())
         ((%attr call 'reserved)
          `((para "A new class cannot override it: guile-gi relies on it for "
                  "every type it defines, so "
                  (code "register-type")
                  " refuses an override of it.")))
         (else
          `((para "To override it in a new class, give "
                  (code "register-type")
                  " "
                  (code ,(format #f "#:vfuncs `((~a . ,procedure))" (%attr call 'vfunc)))
                  ".  The procedure is called as "
                  (code ,(call-signature call "procedure"))
                  "."))))))

    (define (signal type-node node)
      (let* ((scheme (%kid 'scheme node))
             (value (and scheme (%kid 'value scheme)))
             (handler (and scheme (%kid 'call scheme))))
        (if (not (and value handler))
            '()
            (let ((name (or (%attr value 'long-name) (%attr value 'name))))
              `((para (anchor (% (name ,(unique-anchor
                                         (string-append type-node " signal "
                                                        (%attr node 'name)))))))
                (deffn (% (category "Signal") (name ,name))
                  (para "Connect a handler with "
                        (code ,(format #f "(connect object ~a handler)" name))
                        ".  It is called as "
                        (code ,(call-signature handler "handler"))
                        ".")
                  ,@(parameterize ((%parameter-names (parameter-names node)))
                      (append (doc node 'subsubheading)
                              (parameters node handler)))))))))

    (define (callback-section callback)
      (let* ((scheme (%kid 'scheme callback))
             (call (and scheme (%kid 'call scheme)))
             (title (callback-title callback))
             (data (and call (%attr call 'user-data))))
        `((node (% (name ,(%attr callback 'name))))
          (section ,title)
          (deftp (% (category "Callback") (name ,title))
            ,@(if call
                  `((para "A procedure given for it is called as "
                          (code ,(call-signature call "procedure"))
                          "."
                          ,@(if data
                                `("  If the function that it is given to has no user "
                                  "data for it, it is also passed "
                                  (var ,data) ", last.")
                                '())))
                  '())
            ,@(parameterize ((%parameter-names (parameter-names callback)))
                (append (doc callback 'subheading)
                        (if call (parameters callback call) '())))))))

    ;; What a parameter, or the return value, is in the Scheme
    ;; procedure, from its <role>: where it isn't an argument, why.
    (define (role-text role roles)
      (let ((name (%attr role 'name))
            (parent (%attr role 'parent)))
        (match (%attr role 'kind)
          ("input"
           (if (equal? (%attr role 'optional) "1")
               '("Passed, or left out.")
               '("Passed.")))
          ("output" '("Returned."))
          ("inout" '("Passed, and returned."))
          ("filled" '("Passed, filled in, and returned."))
          ("length"
           (if (and parent (member (assoc-ref roles parent) '("output" "inout" "filled")))
               `("Not returned: it is the length of " (var ,parent) ".")
               `("Not passed: guile-gi gives the length of "
                 ,@(if parent `((var ,parent)) '("the array"))
                 ".")))
          ("supplied" '("Not passed: guile-gi supplies it."))
          ("own-data" '("Not passed: it is the user data that guile-gi supplied."))
          ("fill" '("Passed, for the procedure to fill in."))
          ("implementor"
           ;; The class whose implementation to call, as a class or a
           ;; GType number.
           (let* ((vt (%kid 'value-type role))
                  (class (and vt (%attr vt 'class)))
                  (ref (and class
                            (if (%attr vt 'type)
                                (doc-link links manual (string-append "type " (%attr vt 'type)) class)
                                `(code ,class)))))
             `("Passed: the class whose implementation to call"
               ,@(cond
                  ((not ref) '())
                  ((%attr role 'interface) `(": a class that implements " ,ref))
                  (else `(": " ,ref ", or a class that derives from it")))
               ", or its GType number.")))
          ("skipped" '("Not returned."))
          (_ '()))))

    (define (parameters node proc)
      (let* ((params (%kid 'parameters node))
             (params (if params (cdr params) '()))
             ;; The Scheme names, in the order the procedure has them.
             (order (append (%args proc)
                            (append-map %name ((xpath:sxpath '(return)) proc))))
             (position (lambda (name)
                         (or (list-index (cut equal? name <>) order)
                             (length order))))
             (param-role
              (lambda (param)
                (let ((roles ((xpath:sxpath '(role)) param)))
                  (and (pair? roles) (car roles)))))
             ;; Each Scheme name's kind, for array lengths.
             (roles (filter-map (lambda (param)
                                  (let ((role (param-role param)))
                                    (and role (cons (%attr role 'name) (%attr role 'kind)))))
                                (append params
                                        (let ((return (%kid 'return-value node)))
                                          (if return (list return) '())))))
             (callback-ref
              (lambda (param)
                ;; A parameter whose type is a callback refers to it.
                (let* ((types ((xpath:sxpath '(type @ name *text*)) param))
                       (type (and (pair? types) (car types)))
                       (key (and type
                                 (string-append "callback "
                                                (if (string-index type #\.)
                                                    type
                                                    (string-append ns-name "." type))))))
                  (if (and key (assoc-ref links key))
                      `((para "See " ,(doc-link links manual key type)
                              " for how it is called."))
                      '()))))
             ;; A <call> is a procedure that C calls, whose arguments
             ;; C gives, and whose returns it takes.
             (call? (eq? (car proc) 'call))
             (direction
              (lambda (kind)
                (if (member kind '("output" "fill"))
                    (if call? 'in 'out)
                    (if call? 'out 'in))))
             (typed-role-text
              (lambda (role)
                (let* ((text (role-text role roles))
                       (vt (%kid 'value-type role))
                       (kind (%attr role 'kind))
                       ;; What is passed, and what is returned, of an
                       ;; in/out value, which can differ.
                       (passed (and vt (value-type-text links manual vt (if call? 'out 'in))))
                       (returned (and vt (value-type-text links manual vt (if call? 'in 'out)))))
                  (cond
                   ((or (equal? kind "implementor")
                        (not (and vt (pair? text) (string? (last text))
                                  (string-suffix? "." (last text)))))
                    text)
                   ((and (member kind '("inout" "filled"))
                         (not (equal? passed returned)))
                    `("Passed: " ,@passed ".  "
                      ,(if (equal? kind "filled")
                           "It is filled in, and returned: "
                           "Returned: ")
                      ,@returned "."))
                   (else
                    (append (drop-right text 1)
                            (list (string-drop-right (last text) 1) ": ")
                            (value-type-text links manual vt (direction kind))
                            '(".")))))))
             (entry
              (lambda (param heading)
                (let ((role (param-role param)))
                  `(entry (% (heading ,heading))
                          ,@(if role `((para ,@(typed-role-text role))) '())
                          ,@(doc param 'subsubheading)
                          ,@(callback-ref param)))))
             (entries
              (map cdr
                   (stable-sort
                    (filter-map
                     (lambda (param)
                       (case (car param)
                         ((instance-parameter) (cons (position "self") (entry param "self")))
                         ((parameter)
                          (let* ((role (param-role param))
                                 (name (if role
                                           (%attr role 'name)
                                           (dashes (%attr param 'name)))))
                            (cons (position name) (entry param name))))
                         ((return-value)
                          (let ((role (param-role param)))
                            (and role (equal? (%attr role 'kind) "output")
                                 (cons (position "%return") (entry param "%return")))))
                         (else #f)))
                     (append params
                             (let ((return (%kid 'return-value node)))
                               (if return (list return) '()))))
                    (lambda (a b) (< (car a) (car b)))))))
        (if (null? entries)
            '()
            `((table (% (formatter (var))) ,@entries)))))

    ;; The C names of NODE's parameters, which its documentation uses,
    ;; and their Scheme names.
    (define (parameter-names node)
      (let ((params (%kid 'parameters node)))
        (if params
            (filter-map
             (lambda (param)
               (and (pair? param)
                    (memq (car param) '(parameter instance-parameter))
                    (%attr param 'name)
                    (cons (%attr param 'name)
                          (if (eq? (car param) 'instance-parameter)
                              "self"
                              (let ((roles ((xpath:sxpath '(role @ name *text*)) param)))
                                (if (pair? roles) (car roles) (dashes (%attr param 'name))))))))
             (cdr params))
            '())))

    (define (accessor type-node prop)
      (let* ((scheme (%kid 'scheme prop))
             (acc (and scheme (%kid 'accessor scheme)))
             (readable? (and acc (equal? (%attr acc 'readable) "1")))
             (writable? (and acc (equal? (%attr acc 'writable) "1")))
             (construct-only? (equal? (%attr prop 'construct-only) "1"))
             (name (and acc (%attr acc 'long-name))))
        (if (not acc)
            '()
            `((para (anchor (% (name ,(unique-anchor
                                       (string-append type-node " property "
                                                      (%attr prop 'name)))))))
              (deffn (% (category "Property")
                        (name ,name)
                        (arguments "self"))
                ,@(doc prop 'subsubheading)
                ,@(let ((vt (%kid 'value-type acc)))
                    (if vt
                        `((para "Its value is "
                                ,@(value-type-text links manual vt
                                                   (cond
                                                    ((and readable? (or writable? construct-only?))
                                                     'both)
                                                    (readable? 'out)
                                                    (else 'in)))
                                "."))
                        '()))
                (para
                 ,@(cond
                    (construct-only?
                     `("It can only be set when the object is made, with "
                       (code ,(string-append "#:" (%attr prop 'name)))
                       "."
                       ,@(if readable? '() '("  It cannot be read."))))
                    ((and readable? writable?)
                     `("Set it with " (code ,(format #f "(set! (~a self) value)" name)) "."))
                    (writable?
                     `("It can only be set, with "
                       (code ,(format #f "(set! (~a self) value)" name)) "."))
                    (else '("It is read only.")))))))))

    (define (members type)
      (let ((entries
             (filter-map
              (lambda (member)
                (let ((symbol (scheme-name member)))
                  (and symbol
                       `(entry (% (heading ,symbol))
                               ,@(doc member 'subsubheading)))))
              (%kids 'member type))))
        (if (null? entries)
            '()
            `((subheading "Members")
              (table (% (formatter (code))) ,@entries)))))

    (define (fields type)
      (let ((entries
             (filter-map
              (lambda (field)
                (and (not (equal? (%attr field 'private) "1"))
                     `(entry (% (heading ,(dashes (%attr field 'name))))
                             ,@(doc field 'subsubheading))))
              (%kids 'field type))))
        (if (null? entries)
            '()
            `((subheading "Fields")
              (table (% (formatter (code))) ,@entries)))))

    (define (section title items)
      (if (null? items) '() (cons `(subheading ,title) items)))

    (define (type-section ns type kind)
      (let* ((node (type-node type))
             (name (scheme-name type))
             (parent (%attr type 'parent)))
        `((node (% (name ,node)))
          (section ,name)
          (deftp (% (category ,(case kind
                                 ((class) "Class")
                                 ((interface) "Interface")
                                 ((enumeration) "Enumeration")
                                 ((bitfield) "Flags")
                                 ((union) "Union")
                                 (else "Structure")))
                    (name ,name))
            ,@(if parent
                  `((para "It derives from "
                          ,(type-ref links manual
                                     (if (string-index parent #\.)
                                         parent
                                         (string-append (%attr ns 'name) "." parent)))
                          "."))
                  '())
            ,@(doc type 'subheading))
          ,@(members type)
          ,@(fields type)
          ,@(section "Properties"
                     (append-map (cut accessor node <>)
                                 (sort-by-name (%kids 'property type))))
          ,@(section "Procedures"
                     (append-map
                      (lambda (fn)
                        (procedure (if (eq? (car fn) 'method) "Method" "Procedure")
                                   fn
                                   (string-append node " " (%attr fn 'name))))
                      (sort-by-name (append (%kids 'function type)
                                            (%kids 'method type)))))
          ,@(section "Signals"
                     (append-map (cut signal node <>)
                                 (sort-by-name (%kids 'signal type))))
          ,@(section "Virtual methods"
                     (append-map
                      (lambda (vfunc)
                        (procedure "Virtual method" vfunc
                                   (string-append node " vfunc " (%attr vfunc 'name))
                                   (override vfunc)))
                      (sort-by-name (%kids 'virtual-method type)))))))

    (define (chapter kind title)
      (let ((types (append-map
                    (lambda (ns)
                      (map (cut list ns <>)
                           (filter documented? (%kids kind ns))))
                    namespaces)))
        (if (null? types)
            '()
            `((node (% (name ,title)))
              (chapter ,title)
              ,@(append-map (match-lambda ((ns type) (type-section ns type kind)))
                            (sort types
                                  (lambda (a b)
                                    (string<? (scheme-name (cadr a))
                                              (scheme-name (cadr b))))))))))

    (define callbacks
      (let ((cbs (append-map (lambda (ns) (filter documented? (%kids 'callback ns)))
                             namespaces)))
        (if (null? cbs)
            '()
            `((node (% (name "Callbacks")))
              (chapter "Callbacks")
              ,@(append-map callback-section
                            (sort cbs (lambda (a b)
                                        (string<? (callback-title a)
                                                  (callback-title b)))))))))

    (define functions
      (let ((fns (append-map (lambda (ns) (filter documented? (%kids 'function ns)))
                             namespaces)))
        (if (null? fns)
            '()
            `((node (% (name "Functions")))
              (chapter "Functions")
              ,@(append-map (lambda (fn) (procedure "Procedure" fn (%attr fn 'name)))
                            (sort-by-name fns))))))

    (display
     (stexi->texi
      `(texinfo
        (% (title ,title) (filename ,(string-append manual ".info")))
        (node (% (name "Top")))
        (top (% (title ,title)))
        (para "This manual documents the procedures, types and so on that "
              "Guile-GI makes for "
              ,(string-join (map (cut %attr <> 'name) namespaces) ", ")
              ", when its typelib is loaded, for instance with "
              (code
               ,(string-join
                 (map (lambda (ns)
                        (format #f "(use-typelibs (~s ~s))"
                                (%attr ns 'name) (or (%attr ns 'version) "")))
                      namespaces)
                 " "))
              ".  Their descriptions are the library's own, which were "
              "written for C."
              ,@(if guile-gi-manual
                    `("  How Guile-GI makes them, and how to use them, is "
                      "described in "
                      (ref (% (node "Top") (section "the Guile-GI manual")
                              (info-file ,guile-gi-manual)))
                      ".")
                    '()))
        ,@(append-map (cut apply chapter <>) %chapters)
        ,@callbacks
        ,@functions
        (node (% (name "Procedure Index")))
        (unnumbered "Procedure Index")
        (printindex (% (type "fn")))
        (node (% (name "Type Index")))
        (unnumbered "Type Index")
        (printindex (% (type "tp"))))))))

(define (sort-by-name nodes)
  (sort nodes (lambda (a b)
                (string<? (or (scheme-name a) (%attr a 'name) "")
                          (or (scheme-name b) (%attr b 'name) "")))))
