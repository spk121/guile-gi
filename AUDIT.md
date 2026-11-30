# Audit of guile-gi for the first beta: issues to investigate

Audited at commit d71157c, against GTK 4.14.5, GLib 2.80.0 and Guile 3.0
on Ubuntu 24.04 (x86-64).  The goal was: can a regular GTK4 program do
everything it needs, and where does the binding crash, corrupt memory
or surprise the user?

Each issue says how it was established:

- **Confirmed** - reproduced by running the snippet shown.
- **By reading** - found in the code, not run.  Verify before fixing.

Priorities: **P1** crash or memory corruption reachable from ordinary
Scheme code, or a gap that blocks a common GTK4 task; **P2** wrong or
surprising behaviour with a workaround; **P3** leaks, portability,
polish.

Not covered: `src/parser/gig_girepository.c` and `(gi girepository)`,
`src/gig_document.c` and `(gi documentation)`, `src/gig_logging.c`,
`src/func/gig_field.c`, and the field accessors of
`src/type/gig_foreign_struct.c` were not read closely.  The test suite
was not run: `g-ir-scanner` is broken in the audit sandbox (a Python
packaging problem there, not a project problem).

## How the snippets were run

All snippets assume this preamble, run under `xvfb-run` with
`tools/uninstalled-env guile --no-auto-compile`:

```scheme
(use-modules (gi) (gi repository) (gi types) (gi util) (oop goops))
(use-typelibs ("GLib" "2.0") ("GObject" "2.0") ("Gio" "2.0") ("Gtk" "4.0")
              ("Gdk" "4.0") ("Graphene" "1.0") ("Pango" "1.0") ("Gsk" "4.0"))
((@ (gi Gtk-4.0) init))
```

The list of unbound functions in section B came from loading every info
of each namespace with `GIG_DEBUG=all G_MESSAGES_DEBUG=all` and
searching the output for `invalid argument map` and `not loading`:

```scheme
(for-each (lambda (ns ver) (require ns ver) (for-each load (infos ns #t)))
          '("GLib" "GObject" "Gio" "cairo" "Graphene" "Pango" "PangoCairo"
            "GdkPixbuf" "Gdk" "Gsk" "Gtk")
          '("2.0" "2.0" "2.0" "1.0" "1.0" "1.0" "1.0" "2.0" "4.0" "4.0" "4.0"))
```

---

## A. Crashes and memory safety

### A1. P1 - A C array of GType returned from C exits the process (Confirmed)

`c_native_array_to_scm` (`src/func/gig_argument.c:2000`) has no case for
element type `G_TYPE_GTYPE`, whose fundamental type is `G_TYPE_POINTER`,
so it reaches `UNHANDLED` at line 2269.  `gig_error` is fatal: the
process prints the message and exits with status 1, with no Scheme
error to catch.

```scheme
(type-children (get-gtype <GtkWidget>))
(content-formats:get-gtypes (content-formats:new-for-gtype G_TYPE_STRING))
;; ERROR: unhandled argument type 'pointer to CArray of type gpointer' ...:2269
```

`gdk_content_formats_get_gtypes` is part of ordinary drag-and-drop and
clipboard code.  Passing a GType array to C already works
(`scm_to_c_native_gtype_array`); only the return direction is missing.

### A2. P1 - Arrays of fundamental instance types exit the process (Confirmed)

Arrays whose elements are library-defined fundamental types
(GskRenderNode, GtkExpression, GdkEvent) are handled in neither
direction.  Passing one reaches `UNHANDLED` at
`src/func/gig_argument.c:831`; returning one would reach line 2269.

```scheme
(let ((r (rect:alloc)) (c (make <GdkRGBA>)))
  (rect:init r 0 0 1 1)
  (container-node:new (vector (color-node:new c r))))
;; ERROR: unhandled argument type 'pointer to CArray of type gpointer' ...:831
```

Arrays of `GParamSpec` (fundamental `G_TYPE_PARAM`) have the same gap by
reading.

### A3. P1 - `UNHANDLED` should raise a Scheme error, not exit (By reading, follows from A1/A2)

Every `UNHANDLED` in `gig_argument.c` and `assert_not_reached()` in the
marshalling path ends the process.  A function that was bound and then
turns out to be unconvertible at call time should raise a catchable
Scheme error naming the function and argument.  Better still, detect
these cases when the argument map is built (`gig_amap_new`) so the
function is reported as unbound at load time, like other unrepresentable
functions.

### A4. P1 - Nullable object, interface and boxed arguments are not type checked (Confirmed)

Type checking of arguments comes from the GOOPS specializers built in
`make_formals` (`src/func/gig_function.c:316`), which skips nullable
arguments so that `#f` is accepted.  The converters then do no check of
their own:

- `scm_to_c_interface` (`gig_argument.c:305`) and `scm_to_c_boxed`
  (`:646`) call `gig_type_peek_object`, which returns NULL with only a
  `g_critical` for a non-instance (`gig_type_peek_typed_object`,
  `src/type/gig_type.c:493`), and returns the raw pointer for an instance
  of any other class.
- `scm_to_c_boxed` never compares the object's GType with `meta->gtype`.

```scheme
(drop-down:new "foo" #f)
;; GuileGI-CRITICAL: gig_type_peek_typed_object: assertion ... failed
;; Segmentation fault

(main-loop:new (make <GdkRGBA>) #f)   ; wants a GMainContext or #f
;; GLib-CRITICAL: g_main_context_ref: assertion 'old_ref_count > 0' failed
;; returns a <GMainLoop> built on a GdkRGBA's memory
```

Nullable arguments are very common in GTK4.  Each converter should check
`g_type_is_a(type of object, meta->gtype)` and raise `wrong-type-arg`.
`scm_to_c_object` and `scm_to_c_fundamental_instance` already do this.
The same missing check applies to boxed and variant elements of arrays
in `scm_to_c_native_interface_array` (`:1476`), where a NULL element
also reaches `g_object_ref(NULL)` / `g_variant_ref(NULL)`.

### A5. P1 - `make` on an abstract or non-object class aborts (Confirmed)

`gig_i_scm_make_gobject` (`src/type/gig_object.c:127`) only checks
`G_TYPE_IS_CLASSED`.  For an abstract type GLib itself aborts in
`g_object_new_with_properties`; a classed non-object type that slipped
through would hit `assert(obj)` at line 189.

```scheme
(make <GtkWidget>)
;; GLib-GObject-ERROR: cannot create instance of abstract (non-instantiatable) type 'GtkWidget'
;; Trace/breakpoint trap
```

Check `G_TYPE_IS_OBJECT`, `G_TYPE_IS_INSTANTIATABLE` and
`!G_TYPE_IS_ABSTRACT` first and raise a Scheme error.

### A6. P2 - An omitted optional caller-allocated output is given an 8-byte box (By reading)

In `gig_callable_prepare_invoke` (`src/func/gig_args_store.c:110`) every
output left NULL is pointed at an 8-byte `GIArgument` box.  For an
optional caller-allocated struct that the caller leaves out, C writes
the whole struct into that box (overflow for structs larger than 8
bytes), and `convert_output_args` then treats the box's bytes as a
pointer to the struct and copies from it.  In the GTK4 stack only
`gsk_path_point_get_curvature` (`center`) has this shape today, but any
library can.  Either pass NULL to C for an omitted optional output and
return `#f`, or allocate the struct.

### A7. P2 - `%allocate-boxed` memory is freed with the type's own free function (By reading)

`scm_allocate_boxed` (`src/type/gig_type.c:1011`) allocates with
`g_malloc0` and registers the boxed type's free function as finalizer.
That is only correct when the type's free function is `g_free`.  With
GLib older than 2.76 (the NEWS says 2.72 is tested), types freed with
`g_slice_free`, such as `GtkTextIter` in GTK 4.6, are returned to the
slice allocator although they came from malloc.  Types whose free
function does more than release the block are also at risk.  Consider
freeing these with `g_free` (track "allocated by us" on the wrapper), or
allocating through `g_boxed_copy` of a zeroed stack buffer.

### A8. P3 - Signals handled by `gig_closure` do not enter Guile mode (By reading)

`_gig_closure_marshal` (`src/type/gig_closure.c:129`) is used for
signals without typelib data (signals defined with `register-type`, and
any signal `make_signal_closure` can't represent).  Unlike
`callback_binding`, it calls into Guile without `scm_init_guile` /
`scm_with_guile`, so emitting such a signal from a thread GLib created
would crash.

---

## B. Gaps for common GTK4 programs

### B1. P1 - Destroy-notify and user-data arguments are exposed, and a non-nullable destroy notify must be a procedure (Confirmed)

`arg_map_determine_argument_presence` (`src/func/gig_arg_map.c`) makes
every input argument a Scheme argument, including a callback's
`user_data` and `GDestroyNotify`.  When the typelib doesn't mark the
destroy notify nullable, its specializer is `<applicable>` and
`scm_to_c_pointer` rejects `#f`, so the natural call fails:

```scheme
(define da (drawing-area:new))
(drawing-area:set-draw-func da (lambda (area cr w h) #t))
;; No applicable method for drawing-area:set-draw-func
(drawing-area:set-draw-func da (lambda (area cr w h) #t) #f #f)
;; No applicable method for drawing-area:set-draw-func
(drawing-area:set-draw-func da (lambda (area cr w h) #t) #f (lambda _ #f))
;; works
```

The same holds for `tree-list-model:new`, `list-box:bind-model`,
`flow-box:bind-model`, `list-box:set-sort-func`/`set-filter-func`
variants, and most other GTK4 functions that take a callback with a
destroy notify.  Passing a dummy procedure also defeats
`attach_destroy_notifies`, which only installs guile-gi's own notify
when both user data and destroy are NULL, so the Scheme callback is then
never released.

Recommended: drop from the Scheme signature any argument that is the
`closure` or `destroy` of a callback argument (the indices are already
in `GigTypeMeta`), and always supply guile-gi's own.  This changes
arities, so it is worth doing before the beta.  At the least, accept
`#f` for every destroy notify.

### B2. P1 - `gconstpointer` callback arguments arrive as raw pointers, with no way to turn them into objects (Confirmed)

`GCompareDataFunc`, `GEqualFunc` and similar take `gconstpointer`.
GTK4's standard way to sort and search list models uses them:

```scheme
(custom-sorter:new (lambda (a b . rest) ...) #f #f)
;; a and b are #<pointer 0x...>, not the items
(list-store:sort store (lambda (a b data) ...) #f)                 ; same
(list-store:find-with-equal-func store item (lambda (a b) ...))    ; same
```

There is no public procedure to wrap a pointer as its GObject (or boxed)
class.  Add one (for example `pointer->object`, which checks
`G_IS_OBJECT`, finds the instance's class and takes a reference), and
document it next to these functions.  Optionally special-case the well
known cases (GtkCustomSorter, GListStore) so they receive objects.

### B3. P1 - Plain structs without a GType that still need hand-written wrappers

219 callables in GLib, GObject, Gio, Pango, GdkPixbuf, Gsk and Gtk are
left unbound because an argument is a struct without a GType.  The
foreign-struct table in `src/type/gig_foreign_struct.c` (`all_structs`,
line 326) already has the machinery; these are the additions that
matter for ordinary GTK4 programs, most important first:

| Struct | Unbound because of it | Why it matters |
|---|---|---|
| `PangoRectangle` (4 ints) | `layout:get-extents!`, `get-pixel-extents!`, `get-cursor-pos!`, `get-caret-pos!`, `index-to-pos!`; all `layout-line:` and `layout-iter:` extents; `font:get-glyph-extents!`; `glyph-string:extents!`; `extents-to-pixels`; `matrix:transform-rectangle!`; `attr-shape-new` | Any custom widget that draws or measures text.  `layout:get-pixel-size` is the only measurement left. |
| `GActionEntry` | `action-map:add-action-entries`, `remove-action-entries`, `simple-action-group:add-entries` | The usual way to declare application and window actions.  The struct holds callbacks, so a Scheme-level helper that builds `GSimpleAction`s from a list may be simpler than a struct wrapper. |
| `GOptionEntry` | `application:add-main-option-entries`, `option-group:add-entries` | Command-line options.  `application:add-main-option` is a workaround. |
| `GskPathPoint` (has a GType, but the typelib gives size 0) | `(make <GskPathPoint>)` raises "Value out of range: 0", so the 8 functions that fill one in (`path:get-start-point!`, `get-end-point!`, `get-closest-point!`, `path-measure:get-point!`, ...) can't be called | GskPath drawing, new in GTK 4.14.  Needs a hand-coded size (Confirmed). |
| `PangoLogAttr` | `layout:get-log-attrs`, `get-log-attrs-readonly`, `break`, `get-log-attrs` | Text editors: cursor and word boundaries. |
| `GtkAccessibleTextRange` | `accessible-text:do-get-attributes`, `do-get-selection` | Implementing GtkAccessibleText on a custom text widget. |
| `PangoGlyphInfo`, `PangoAnalysis`, `PangoAttr*` views | `text-node:get-glyphs`, `glyph-string:` functions, `attribute:as-*` | Low-level text; rare. |
| `GtkBuildableParser`, `GMarkupParser` | `buildable:do-custom-tag-start`, `buildable-parse-context:push`, `markup-parse-context:new` | Custom `<tags>` in .ui files; rare. |
| `GLogField`, `GSourceFuncs`, `GInputVector`/`GOutputVector`, `GTimeVal`, `GDBusInterfaceVTable` users | `log-set-writer-func`, `source:new`, socket message and `writev` functions, deprecated time functions, `dbus-connection:register-subtree` | Rare in GTK4 applications; mostly have alternatives. |

The complete list is reproducible with the loop under "How the snippets
were run".

### B4. P1 - No class-level API for custom widgets: templates, CSS name, actions, bindings (Confirmed unbound)

`GtkWidgetClass` and the other class structs have no GType, so their
methods are not bound, and `register-type` has no class-init hook.
Missing for widgets written in Scheme:

- composite templates: `gtk_widget_class_set_template*`,
  `bind_template_child_full`, `bind_template_callback_full`, and
  `gtk_widget_init_template` at instance init;
- `gtk_widget_class_set_css_name`, `set_layout_manager_type`,
  `set_accessible_role`;
- `gtk_widget_class_install_action`, `install_property_action`,
  `add_binding*`, `add_shortcut`.

Templates are how most current GTK4 applications define their windows.
Suggested: keyword arguments to `register-type` (`#:template`,
`#:css-name`, `#:layout-manager`, `#:actions`, ...) applied in
`gig_user_class_init` (`src/type/gig_object.c`), plus a Scheme
`GtkBuilderScope` so template and `GtkBuilder` signal handlers resolve
to Scheme procedures.

Related: `set_property`, `get_property`, `finalize` and `constructor`
are reserved (`is_reserved`, `src/func/gig_vfunc.c:273`), so a
Scheme-defined type cannot compute a property or react to one being set
except through `notify`.  Per-property getter and setter procedures in
`register-type` would cover this.

### B5. P2 - `GskGLRenderer`, `GskNglRenderer` and `GskVulkanRenderer` are not loaded (Confirmed)

`load_info` (`src/gig_repository.c`) refuses a type when one of its
interfaces or its parent has no introspection data (here
`GdkDmabufDownloader` and `GskGpuRenderer`, both private).  A private
interface or parent should not block the public type: skip the unknown
interface, and use the nearest introspected ancestor as the parent.
Instances returned from C are still wrapped, but the constructors and
methods of these classes are unavailable.

### B6. P2 - Convenience layers other bindings provide (design decision)

Not introspectable, so absent, and each needs an override if wanted:
`g_variant_new`/`g_variant_get` (a Scheme value to GVariant converter by
type string), `gtk_text_buffer_create_tag`, `insert_with_tags`,
`gtk_list_store_set`, `g_object_set`-style multiple property setting.
Decide which belong in the beta.

---

## C. Surprising behaviour

### C1. P1 - After the first error in a callback, later errors are silently dropped until the outer call returns (Confirmed)

`gig_callerr_catch` (`src/core/callerr.c:71`) returns without reporting
when an error is already pending.  In a GUI program the outer call is
`application:run`, which lasts for the life of the program, so after one
handler fails every later failure in any handler is invisible, and each
failing callback just returns zero to C.

```scheme
(define loop (main-loop:new #f #f))
(timeout-add PRIORITY_DEFAULT 200 (lambda _ (main-loop:quit loop) #f) #f #f)
(for-each (lambda (i)
            (timeout-add PRIORITY_DEFAULT (* i 10)
                         (lambda _ (error "boom" i)) #f #f))
          '(1 2 3))
(main-loop:run loop)
;; prints only: guile-gi: error in callback:timeout-add, raised when C returns: boom 1
```

Report every error (rate-limit if a sort comparison is the worry), and
print a backtrace: today only the message is shown, with no indication
of where in the handler it was raised.  Consider a user-settable hook or
parameter for callback errors.

### C2. P2 - A callback's boolean result must be exactly `#t` or `#f` (Confirmed)

`scm_to_c_boolean` (`gig_argument.c:355`) raises `wrong-type-arg` for
anything else.  Scheme convention is that every value but `#f` is true,
and handlers that end in an expression with an unspecified value are
common.  Combined with C1 the result is a handler that quietly stops
working:

```scheme
(timeout-add PRIORITY_DEFAULT 10 (lambda _ 42) #f #f)
;; error in callback:timeout-add: Wrong type (expecting boolean): 42
```

Accept any value as a boolean at least for callback return values and
outputs.  Decide what an unspecified return means for a non-void
callback (currently an error for every type).

### C3. P2 - A callback that returns an interface, variant, param or fundamental instance logs a CRITICAL on every call (Confirmed)

`store_output` (`src/func/gig_callback.c:122`) handles
`G_TYPE_POINTER`, `G_TYPE_BOXED` and `G_TYPE_OBJECT` and sends
everything else through `gig_critical("Unhandled FFI type")` at line 206
before storing the pointer.  `GtkTreeListModelCreateModelFunc` returns a
`GListModel`, so every row expansion prints two CRITICAL lines.  With
`G_DEBUG=fatal-criticals` it aborts.  Add the missing cases.

### C4. P2 - A callback that returns a single `#f` skips all output handling (By reading)

`callback_binding_inner` (`gig_callback.c:463`) treats a result of `#f`
as "return FALSE" and skips the block that stores output arguments.  A
callback with a void return and one output argument (for example a
boolean or nullable object output) that returns `#f` leaves the output
unwritten.

### C5. P2 - Wrappers have no identity (Confirmed)

Every conversion of a C object makes a new Scheme wrapper
(`gig_type_transfer_object`, `gig_type.c:634`).  `equal?` is overridden
and works; `eq?`, `eqv?`, `hashq` tables, `memq`, `assq` and weak tables
do not:

```scheme
(eq? (widget:get-parent label) box)   ; => #f
(hashq-ref table (widget:get-parent label))   ; => #f although box is a key
```

Users will keep per-object state in `hashq` tables and object
properties.  A wrapper cache keyed on the instance (qdata plus a weak
reference, or toggle references) would fix this and also cut allocation.
If it stays as is, document it prominently.

### C6. P2 - Lists are accepted for some array arguments and not others (Confirmed)

Numbers, booleans, strings and enums accept a list or a vector.  GType
arrays (`scm_to_c_native_gtype_array`, `:1436`) and arrays of objects,
boxed values and variants (`scm_to_c_native_interface_array`, `:1476`)
accept only a vector.

```scheme
((@ (gi Gtk-4.0) list-store:new) (list G_TYPE_STRING))
;; Wrong type (expecting GType integer or class): (64)
```

### C7. P3 - Infinities are rejected for `float` arguments (Confirmed)

`scm_to_c_real` (`gig_argument.c:458`) compares with `FLT_MAX`, so
`+inf.0` and `-inf.0` raise `out-of-range`.  They are valid floats
(`gig_value_from_scm` has the same check for float properties).

```scheme
(point:init (point:alloc) +inf.0 1.0)   ; Value out of range: +inf.0
```

### C8. P3 - Enum and flags arguments need explicit conversion (Confirmed, design decision)

`(box:new 'vertical 0)` has no applicable method; the caller must write
`(symbol->enum <GtkOrientation> 'vertical)`.  Properties and GValues
already accept a symbol or a list of symbols (`gig_value_from_scm`).
Accepting them for function arguments would make GTK code much shorter.

### C9. P3 - A NULL string that the typelib doesn't mark nullable becomes `""` (By reading)

`c_string_to_scm` (`gig_argument.c:1950`) returns an empty string, while
NULL objects and boxed values in the same position become `#f` (a
deliberate change, per NEWS).  Choose one rule.

---

## D. Leaks and smaller correctness problems

All by reading unless marked.

- **D1. P3** `TRANSFER` in `c_native_array_to_scm` (`gig_argument.c:2020`)
  copies a numeric array unless transfer is everything.  With transfer
  container the caller owns the array and it is never freed.  A
  zero-length array with transfer everything is not freed either.  The
  unichar and boolean cases free only on transfer everything, with the
  same container leak.
- **D2. P3** `c_garray_to_scm` (`:2300`) with transfer everything
  converts the elements as transfer nothing, taking new references, then
  frees the array without releasing the elements it owned: objects,
  boxed values and variants in a transferred GArray leak.
- **D3. P3** In/out arguments: `store_argument`
  (`src/func/gig_args_store.c:310`) frees the indirection box only when
  transfer is nothing.
- **D4. P3** Values a callback returns with transfer nothing (strings,
  lists, arrays) are converted with no free list and leak on every call,
  for example a vfunc returning `const char *`.  An object or boxed value
  returned with transfer nothing is a borrowed pointer that dangles once
  the Scheme wrapper is collected.  A per-callback slot that keeps the
  last returned value alive would cover both.
- **D5. P3** `scm_to_c_list` (`:564`) leaks its temporary array if an
  element fails to convert, and leaks the list nodes when there is no
  free list.  The partially filled table in `scm_to_c_ghashtable` and
  the references already taken in `scm_to_c_native_interface_array`
  leak the same way on a conversion error.
- **D6. P3** `gig_value_from_scm` (`src/type/gig_value.c`) has no case
  for `G_TYPE_PARAM`: it logs "unhandled value type" and fails.  For
  object values it calls `gig_type_peek_object` on a non-instance before
  checking, which logs a CRITICAL and then reports a wrong type.
- **D7. P3** Outputs are not converted, so not released, when the C
  function returns a `GError` (`gig_callable_return_value`,
  `gig_args_store.c`).
- **D8. P3** `gig_i_scm_emit` (`src/type/gig_object.c`) leaks the GValue
  array, and what it holds, if an argument fails to convert.
- **D9. P3** Reference cycles: a handler closure that captures the
  wrapper of the object it is connected to keeps both alive for ever,
  since the closure is protected from the collector until the object is
  finalized.  Common in GUI code; worth documenting, or solving with
  toggle references together with C5.

---

## E. Performance and portability

- **E1. P2 - Debug logging is formatted on every call (By reading).**
  `log_structured` (`src/core/logging.c`) runs `vsnprintf` into a 1 KiB
  buffer before the writer decides whether the domain is enabled.
  `TRACE_S2C`/`TRACE_C2S` (which also call `gig_type_meta_describe`) run
  for every argument, and `gig_amap_dump` (`gig_function.c:452`, `:494`)
  formats several lines per argument on every function call.  Check the
  level and domain before formatting, and hoist `gig_amap_dump` out of
  the invoke path.
- **E2. P3** `gig_type_meta_describe` writes to one static buffer
  (`src/func/gig_data_type.c:347`) from any thread.
- **E3. P3** `callback_list` is a linked list searched linearly by
  `gig_callback_release`, `gig_callback_take_destroy_notify` and the
  forever-scope lookup in `gig_callback_to_c`
  (`src/func/gig_callback.c`).  Each signal connection adds an entry, so
  connecting and disconnecting n handlers is quadratic.  List-view
  factories that connect per row make n large.
- **E4. P3** `function_cache` (`gig_function.c`), the vfunc `invokers`
  table (`gig_vfunc.c`) and `hash_boxed_copies` aside, the load-time
  tables are not guarded by `type_mutex`; loading typelibs from two
  threads at once is unprotected.
- **E5. P3 - Little-endian and x86-64 assumptions.**  Return-value sizes
  read as `v_size` regardless of the length argument's width
  (`gig_args_store.c:360`); list elements read back through
  `v_pointer`; callback results written at their own width instead of
  widened to `ffi_arg` (`store_output`).  All fine on x86-64 and
  aarch64, wrong on big-endian targets.
- **E6. P3 - 32-bit.**  GTypes are used as `hashq` keys through
  `scm_from_size_t` (`gig_type.c:138`, `:483`).  A non-fundamental GType
  is a pointer, which on a 32-bit build can exceed the fixnum range and
  become a bignum that `hashq` can't find.
- **E7. P3** `scm_to_c_ghashtable` walks Guile's hash table buckets with
  `SCM_HASHTABLE_VECTOR`, an internal layout that newer Guile releases
  may change; `scm_hash_fold` is the supported way.

---

## Suggested order

1. A1, A2, A3 - process exits on reachable API; small, local fixes.
2. A4, A5 - type checks; small.
3. B1 - changes procedure arities, so settle it before the beta.
4. C1, C2, C3 - callback errors and results; these decide how debuggable
   a GTK program written with guile-gi is.
5. B2, then B3 starting with `PangoRectangle`, `GskPathPoint` and
   `GActionEntry`.
6. B4 - templates and class-level widget API; the largest piece of new
   work.
7. C5/D9, then the rest.
