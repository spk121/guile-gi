#include <glib-object.h>

#ifndef __EXTRA_H__
#define __EXTRA_H__

#ifndef _GI_EXTERN
#define _GI_EXTERN extern
#endif

#define _GI_TEST_EXTERN _GI_EXTERN

/* Booleans */

_GI_TEST_EXTERN
gboolean
extra_zero_terminated_uint8_array_input (const guint8 *v);

_GI_TEST_EXTERN
gboolean
extra_zero_terminated_int8_array_input (const gint8 *v);

_GI_TEST_EXTERN
gboolean
extra_zero_terminated_int16_array_input (const gint16 *v);

_GI_TEST_EXTERN
gboolean
extra_zero_terminated_int16_array_input_full (gint16 *v);

_GI_TEST_EXTERN
void
extra_zero_terminated_int8_array_output_full (gint8 **v);

_GI_TEST_EXTERN
void
extra_zero_terminated_int16_array_output_full (gint16 **v);

/**
 * ExtraCallbackChars
 */
typedef gboolean (* ExtraCallbackChars) (gchar s8, guchar u8, gunichar u32);

_GI_TEST_EXTERN
gboolean
extra_call_callback_chars(ExtraCallbackChars func, gchar s8, guchar u8, gunichar u32);

/**
 * ExtraCallbackSignedInts
 */
typedef gboolean (* ExtraCallbackSignedInts) (gint x, gshort sx, glong lx, gint8 x8, gint16 x16, gint32 x32, gint64 x64);

_GI_TEST_EXTERN
gboolean
extra_call_callback_signed_ints(ExtraCallbackSignedInts func, gint x, gshort sx, glong lx, gint8 x8, gint16 x16, gint32 x32, gint64 x64);

/**
 * ExtraCallbackUnsignedInts
 */
typedef gboolean (* ExtraCallbackUnsignedInts) (guint x, gushort sx, gulong lx, guint8 x8, guint16 x16, guint32 x32, guint64 x64);

_GI_TEST_EXTERN
gboolean
extra_call_callback_unsigned_ints(ExtraCallbackUnsignedInts func, guint x, gushort sx, gulong lx, guint8 x8, guint16 x16, guint32 x32, guint64 x64);

/**
 * ExtraCallbackFloats
 */
typedef gboolean (* ExtraCallbackFloats) (float f32, double f64);

_GI_TEST_EXTERN
gboolean
extra_call_callback_floats(ExtraCallbackFloats func, float f32, double f64);

/**
 * ExtraCallbackConstStrings
 * @localestring: (type filename):
 */
typedef gboolean (* ExtraCallbackConstStrings) (const gchar *utf8string, const gchar* localestring);

/**
 * ExtraCallbackStrings
 * @localestring: (type filename):
 */
typedef gboolean (* ExtraCallbackStrings) (gchar *utf8string, gchar* localestring);

_GI_TEST_EXTERN
gboolean
extra_call_callback_const_strings_const(ExtraCallbackConstStrings func, const gchar *utf8string, const gchar *localestring);

_GI_TEST_EXTERN
gboolean
extra_call_callback_const_strings(ExtraCallbackConstStrings func, gchar *utf8string, gchar *localestring);

_GI_TEST_EXTERN
gboolean
extra_call_callback_strings(ExtraCallbackStrings func, gchar *utf8string, gchar *localestring);

/**
 * ExtraCallbackPointers
 */
typedef gboolean (* ExtraCallbackPointers) (GObject *obj, gpointer ptr);

_GI_TEST_EXTERN
gboolean
extra_call_callback_pointers(ExtraCallbackPointers func, GObject *obj, gpointer ptr);

/**
 * ExtraCharCallbackChar
 */
typedef gchar (* ExtraCharCallbackChar) (gchar c);

_GI_TEST_EXTERN
gchar
extra_call_callback_char_passthrough(ExtraCharCallbackChar func, gchar c);

/**
 * ExtraCallbackOutSignedInts
 * @s: (out):
 * @ss: (out):
 * @ls: (out):
 * @s8: (out):
 * @s16: (out):
 * @s32: (out):
 * @s64: (out):
 */
typedef void (* ExtraCallbackOutSignedInts) (gint *s, gshort *ss, glong *ls, gint8 *s8, gint16 *s16, gint32 *s32, gint64* s64);

_GI_TEST_EXTERN
gint64
extra_call_callback_out_signed_ints(ExtraCallbackOutSignedInts func);

/**
 * ExtraCallbackOutUnsignedInts
 * @u8: (out):
 * @u16: (out):
 * @u32: (out):
 * @u64: (out):
 */
typedef void (* ExtraCallbackOutUnsignedInts) (guint8 *u8, guint16 *u16, guint32 *u32, guint64* u64);

_GI_TEST_EXTERN
guint64
extra_call_callback_out_unsigned_ints(ExtraCallbackOutUnsignedInts func);

/**
 * ExtraCallbackOutStrings
 * @utf8string: (out) (type utf8):
 * @localestring: (out) (type filename):
 */
typedef void (* ExtraCallbackOutStrings) (gchar **utf8string, gchar **localestring);

_GI_TEST_EXTERN
gboolean
extra_call_callback_out_strings(ExtraCallbackOutStrings func);

/**
 * ExtraCallbackPointerPassthrough
 */
typedef gpointer (* ExtraCallbackPointerPassthrough) (gpointer ptr);

_GI_TEST_EXTERN
gpointer
extra_call_callback_pointer_passthrough(ExtraCallbackPointerPassthrough func, gpointer ptr);

/**
 * ExtraIntCallbackInt
 */
typedef gint (* ExtraIntCallbackInt) (gint c);

/**
 * ExtraCallbackOutFloats
 * @f32: (out):
 * @f64: (out):
 */
typedef void (* ExtraCallbackOutFloats) (float *f32, double *f64);
_GI_TEST_EXTERN

gdouble
extra_call_callback_out_floats(ExtraCallbackOutFloats func);

_GI_TEST_EXTERN
void
extra_return_callback(ExtraIntCallbackInt *func);

_GI_TEST_EXTERN
gboolean
extra_skip_out(gint in, gint *skipped, gint *kept);

_GI_TEST_EXTERN
gchar *
extra_skip_owned(gchar **str);

_GI_TEST_EXTERN
gboolean
extra_skip_bool(void);

/* A struct that callbacks fill in, modify and return, as
   GtkTreeModel's virtual functions do with GtkTreeIter and
   GtkTreePath. */

typedef struct _ExtraCursor ExtraCursor;

/**
 * ExtraCursor:
 * @index: a position
 * @data: whatever the cursor's user stores
 */
struct _ExtraCursor
{
    gint index;
    gpointer data;
};

_GI_TEST_EXTERN
GType
extra_cursor_get_type(void) G_GNUC_CONST;

_GI_TEST_EXTERN
ExtraCursor *
extra_cursor_copy(const ExtraCursor *cursor);

_GI_TEST_EXTERN
void
extra_cursor_free(ExtraCursor *cursor);

/**
 * ExtraCallbackFillCursor:
 * @cursor: (out caller-allocates): the cursor to fill in
 * @index: where to point it
 */
typedef gboolean (* ExtraCallbackFillCursor) (ExtraCursor *cursor, gint index);

_GI_TEST_EXTERN
gint
extra_call_callback_fill_cursor(ExtraCallbackFillCursor func, gint index, gpointer *data);

/**
 * ExtraCallbackAdvanceCursor:
 * @cursor: the cursor to move
 */
typedef gboolean (* ExtraCallbackAdvanceCursor) (ExtraCursor *cursor);

_GI_TEST_EXTERN
gint
extra_call_callback_advance_cursor(ExtraCallbackAdvanceCursor func, gint index);

/**
 * ExtraCallbackNewCursor:
 *
 * Returns: (transfer full): a new cursor
 */
typedef ExtraCursor *(* ExtraCallbackNewCursor) (void);

_GI_TEST_EXTERN
gint
extra_call_callback_new_cursor(ExtraCallbackNewCursor func);

/* Hash tables */

typedef enum
{
    EXTRA_COLOR_RED,
    EXTRA_COLOR_GREEN,
    EXTRA_COLOR_BLUE
} ExtraColor;

typedef enum
{
    EXTRA_STYLE_BOLD = 1 << 0,
    EXTRA_STYLE_ITALIC = 1 << 1,
    EXTRA_STYLE_UNDERLINE = 1 << 2
} ExtraStyle;

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_uint_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_small_ints_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_boolean_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_unichar_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_enum_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_flags_return (void);

_GI_TEST_EXTERN
gboolean
extra_ghashtable_uint_in (GHashTable *h);

_GI_TEST_EXTERN
gboolean
extra_ghashtable_small_ints_in (GHashTable *h);

_GI_TEST_EXTERN
gboolean
extra_ghashtable_boolean_in (GHashTable *h);

_GI_TEST_EXTERN
gboolean
extra_ghashtable_enum_flags_in (GHashTable *colors, GHashTable *styles);

_GI_TEST_EXTERN
gboolean
extra_ghashtable_uint64_keys_in (GHashTable *h);

_GI_TEST_EXTERN
gboolean
extra_ghashtable_float_keys_in (GHashTable *h);

_GI_TEST_EXTERN
guint
extra_ghashtable_object_full_in (GHashTable *h);

_GI_TEST_EXTERN
guint
extra_ghashtable_object_none_in (GHashTable *h);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_object_return (void);

/* NULL results without (nullable) */

_GI_TEST_EXTERN
GVariant *
extra_variant_return_null (void);

_GI_TEST_EXTERN
GTypePlugin *
extra_interface_return_null (void);

_GI_TEST_EXTERN
GObject *
extra_object_return_null (void);

_GI_TEST_EXTERN
gboolean
extra_object_out_null (GObject **object);

_GI_TEST_EXTERN
void
extra_return_null_callback (ExtraIntCallbackInt *func);

/* Callbacks that C keeps */

_GI_TEST_EXTERN
void
extra_store_async_callback (ExtraIntCallbackInt func);

_GI_TEST_EXTERN
void
extra_store_forever_callback (ExtraIntCallbackInt func);

_GI_TEST_EXTERN
gint
extra_run_stored_callback (gint x);

typedef gint (* ExtraIntCallbackIntData) (gint x, gpointer user_data);

_GI_TEST_EXTERN
void
extra_store_notified_callback (ExtraIntCallbackIntData func, gpointer data, GDestroyNotify destroy);

_GI_TEST_EXTERN
gint
extra_run_notified_callback (gint x);

_GI_TEST_EXTERN
void
extra_release_notified_callback (void);

/* GLib arrays lent to C */

_GI_TEST_EXTERN
guint
extra_garray_watch_none (GArray *a);

_GI_TEST_EXTERN
guint
extra_gptrarray_watch_none (GPtrArray *a);

_GI_TEST_EXTERN
guint
extra_gbytearray_watch_none (GByteArray *a);

_GI_TEST_EXTERN
guint
extra_array_elements_cleared (void);

_GI_TEST_EXTERN
guint
extra_garray_object_none_in (GArray *a);

_GI_TEST_EXTERN
guint
extra_garray_object_container_in (GArray *a);

_GI_TEST_EXTERN
guint
extra_garray_object_full_in (GArray *a);

_GI_TEST_EXTERN
guint
extra_gptrarray_object_none_in (GPtrArray *a);

_GI_TEST_EXTERN
guint
extra_gptrarray_object_container_in (GPtrArray *a);

_GI_TEST_EXTERN
guint
extra_gptrarray_object_full_in (GPtrArray *a);

/* C arrays of objects */

_GI_TEST_EXTERN
gsize
extra_object_array_none_in (GObject **objects, gsize n);

_GI_TEST_EXTERN
gsize
extra_object_array_full_in (GObject **objects, gsize n);

/* Boxed values in hash tables */

/**
 * ExtraCounted:
 * @value: its value
 *
 * A boxed type that counts its live copies.
 */
typedef struct _ExtraCounted ExtraCounted;
struct _ExtraCounted
{
    gint value;
};

_GI_TEST_EXTERN
GType
extra_counted_get_type (void) G_GNUC_CONST;

_GI_TEST_EXTERN
ExtraCounted *
extra_counted_new (gint value);

_GI_TEST_EXTERN
ExtraCounted *
extra_counted_copy (const ExtraCounted *counted);

_GI_TEST_EXTERN
void
extra_counted_free (ExtraCounted *counted);

_GI_TEST_EXTERN
gint
extra_counted_live (void);

_GI_TEST_EXTERN
guint
extra_ghashtable_counted_none_in (GHashTable *h);

_GI_TEST_EXTERN
guint
extra_ghashtable_counted_container_in (GHashTable *h);

_GI_TEST_EXTERN
guint
extra_ghashtable_counted_full_in (GHashTable *h);

_GI_TEST_EXTERN
void
extra_ghashtable_counted_keep (GHashTable *h);

_GI_TEST_EXTERN
gint
extra_ghashtable_counted_kept_value (const gchar *key);

_GI_TEST_EXTERN
void
extra_ghashtable_variant_keep (GHashTable *h);

_GI_TEST_EXTERN
gint
extra_ghashtable_variant_kept_value (const gchar *key);

_GI_TEST_EXTERN
gint
extra_variant_full_in (GVariant *v);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_counted_none_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_counted_container_return (void);

_GI_TEST_EXTERN
GHashTable *
extra_ghashtable_counted_full_return (void);

_GI_TEST_EXTERN
guint
extra_uint8_array_container_in (guint8 *bytes, gsize n);

/* Arguments given to C before one that fails to convert */

_GI_TEST_EXTERN
gint
extra_take_object_then_int (GObject *object, gint n);

_GI_TEST_EXTERN
gint
extra_take_counted_then_int (ExtraCounted *counted, gint n);

_GI_TEST_EXTERN
gint
extra_take_table_then_int (GHashTable *h, gint n);

_GI_TEST_EXTERN
gint
extra_store_async_callback_then_int (ExtraIntCallbackInt func, gint n);

/* An interface with a property */

/**
 * ExtraLabeled:
 *
 * An interface with a "label" property.
 */
typedef struct _ExtraLabeled ExtraLabeled;
typedef struct _ExtraLabeledInterface ExtraLabeledInterface;

/**
 * ExtraLabeledInterface:
 * @g_iface: the parent interface
 */
struct _ExtraLabeledInterface
{
    GTypeInterface g_iface;
};

_GI_TEST_EXTERN
GType
extra_labeled_get_type (void) G_GNUC_CONST;

_GI_TEST_EXTERN
gchar *
extra_labeled_get_label (ExtraLabeled *self);

/* An object with signals */

/**
 * ExtraEmitter:
 *
 * An object whose signals have arguments that need introspection
 * data to be converted.
 */
typedef struct _ExtraEmitter ExtraEmitter;
typedef struct _ExtraEmitterClass ExtraEmitterClass;

struct _ExtraEmitter
{
    GObject parent;
};

/**
 * ExtraEmitterClass:
 * @parent_class: the parent class
 */
struct _ExtraEmitterClass
{
    GObjectClass parent_class;
};

_GI_TEST_EXTERN
GType
extra_emitter_get_type (void) G_GNUC_CONST;

_GI_TEST_EXTERN
ExtraEmitter *
extra_emitter_new (void);

_GI_TEST_EXTERN
gint
extra_emitter_emit_strings (ExtraEmitter *self);

_GI_TEST_EXTERN
gint
extra_emitter_emit_objects (ExtraEmitter *self);

_GI_TEST_EXTERN
gint
extra_emitter_emit_out (ExtraEmitter *self);

_GI_TEST_EXTERN
GObject **
extra_object_array_container_return (GObject *object, gsize *n);

_GI_TEST_EXTERN
gboolean
extra_variant_nullable_in (GVariant *v);

_GI_TEST_EXTERN
gboolean
extra_variant_in (GVariant *v);

/* GErrors */

_GI_TEST_EXTERN
gboolean
extra_fail_with_io_error (gint code, GError **error);

typedef gboolean (* ExtraThrowingCallback) (GError **error);

_GI_TEST_EXTERN
gboolean
extra_call_throwing_callback (ExtraThrowingCallback func, gchar **domain, gint *code);

/* Arrays of GTypes, param specs and fundamental instances */

_GI_TEST_EXTERN
GType *
extra_gtype_array_return (guint *n);

_GI_TEST_EXTERN
gchar *
extra_param_array_names (GParamSpec **specs, gsize n);

_GI_TEST_EXTERN
GParamSpec **
extra_param_array_return (gsize *n);

/* Nullable arguments */

_GI_TEST_EXTERN
gboolean
extra_nullable_labeled_in (ExtraLabeled *labeled);

_GI_TEST_EXTERN
gint
extra_nullable_counted_in (ExtraCounted *counted);

_GI_TEST_EXTERN
gint
extra_counted_array_sum (ExtraCounted **counted, gsize n);

_GI_TEST_EXTERN
void
extra_store_two_notified_callbacks (ExtraIntCallbackIntData first, ExtraIntCallbackIntData second,
                                    gpointer data, GDestroyNotify destroy);

_GI_TEST_EXTERN
void
extra_run_two_notified_callbacks (gint x, gint *first, gint *second);

_GI_TEST_EXTERN
void
extra_release_two_notified_callbacks (void);

/* Callbacks returning interfaces and variants */

/**
 * ExtraLabeledCallback:
 *
 * Returns: (transfer none): an #ExtraLabeled
 */
typedef ExtraLabeled *(* ExtraLabeledCallback) (void);

/**
 * ExtraVariantCallback:
 *
 * Returns: (transfer none): a variant
 */
typedef GVariant *(* ExtraVariantCallback) (void);

_GI_TEST_EXTERN
gchar *
extra_call_labeled_callback (ExtraLabeledCallback func);

_GI_TEST_EXTERN
gint
extra_call_variant_callback (ExtraVariantCallback func);

_GI_TEST_EXTERN
void
extra_object_ref_unref_in_threads (GObject *object, gint n_threads, gint n_times);

_GI_TEST_EXTERN
void
extra_emit_in_thread (GObject *object, const gchar *signal);

_GI_TEST_EXTERN
void
extra_disconnect_in_thread (GObject *object, gulong handler);

/**
 * ExtraBooleanOutCallback:
 * @out: (out):
 */
typedef void (* ExtraBooleanOutCallback) (gboolean *out);

_GI_TEST_EXTERN
gboolean
extra_call_boolean_out_callback (ExtraBooleanOutCallback func);

_GI_TEST_EXTERN
gsize
extra_count_object_types (const GType *types, gsize n_types);

_GI_TEST_EXTERN
const gchar *
extra_unmarked_null_string_return (void);

_GI_TEST_EXTERN
gint *
extra_int_array_container_return (gint *length);

_GI_TEST_EXTERN
gboolean *
extra_boolean_array_container_return (gint *length);

_GI_TEST_EXTERN
gint *
extra_empty_int_array_full_return (gint *length);

_GI_TEST_EXTERN
gint *
extra_int_array_full_return (gint *length);

_GI_TEST_EXTERN
GArray *
extra_object_garray_full_return (void);

/**
 * ExtraStringReturnCallback:
 *
 * Returns: (transfer none): a string the callback keeps
 */
typedef const gchar *(* ExtraStringReturnCallback) (void);

_GI_TEST_EXTERN
gsize
extra_call_string_return_callback (ExtraStringReturnCallback func, gint n_times);

/**
 * ExtraObjectReturnCallback:
 *
 * Returns: (transfer none): an object the callback keeps
 */
typedef GObject *(* ExtraObjectReturnCallback) (void);

typedef void (* ExtraVoidCallback) (void);

_GI_TEST_EXTERN
gboolean
extra_object_return_callback_survives (ExtraObjectReturnCallback func, ExtraVoidCallback meanwhile);

_GI_TEST_EXTERN
gboolean
extra_fail_after_output (gchar **out, GError **error);

#endif /* _EXTRA_H_ */
