#ifdef HAVE_CONFIG_H
#include "config.h"
#endif

#include "extra.h"

#include <string.h>
#include <stdlib.h>

/**
 * extra_zero_terminated_uint8_array_input
 * @v: (array zero-terminated) (transfer none):
 */
gboolean
extra_zero_terminated_uint8_array_input (const guint8 *v)
{
    return (v[0] == 1) && (v[1] == 2) && (v[2] == 3) && (v[3] == 0);
}

/**
 * extra_zero_terminated_int8_array_input
 * @v: (array zero-terminated) (transfer none):
 */
gboolean
extra_zero_terminated_int8_array_input (const gint8 *v)
{
    return (v[0] == 1) && (v[1] == 2) && (v[2] == 3) && (v[3] == 0);
}

/**
 * extra_zero_terminated_int16_array_input
 * @v: (array zero-terminated) (transfer none):
 */
gboolean
extra_zero_terminated_int16_array_input (const gint16 *v)
{
    return (v[0] == 1) && (v[1] == 2) && (v[2] == 3) && (v[3] == 0);
}

/**
 * extra_zero_terminated_int16_array_input_full
 * @v: (array zero-terminated) (transfer full):
 */
gboolean
extra_zero_terminated_int16_array_input_full (gint16 *v)
{
    // So the zero-terminated array 'v' belongs to this procedure,
    // so I should be able to free it or mutate it.
    gboolean test1 = (v[0] == 1) && (v[1] == 2) && (v[2] == 3) && (v[3] == 0);
    v[0] = 0;
    free(v);
    v = NULL;
    return test1;
}

/**
 * extra_zero_terminated_int8_array_output_full
 * @v: (out) (array zero-terminated) (transfer full):
 */
void
extra_zero_terminated_int8_array_output_full (gint8 **v)
{
    *v = (gint8 *) g_malloc0_n(10, sizeof(gint8));
    for (gint8 i = 0; i < 9; i ++)
        (*v)[i] = 9 - i;

}

/**
 * extra_zero_terminated_int16_array_output_full
 * @v: (out) (array zero-terminated) (transfer full):
 */
void
extra_zero_terminated_int16_array_output_full (gint16 **v)
{
    *v = (gint16 *) g_malloc0_n(10, sizeof(gint16));
    for (gint16 i = 0; i < 9; i ++)
        (*v)[i] = 9 - i;
}

/**
 * extra_call_callback_chars:
 * @func: (scope call):
 */
gboolean
extra_call_callback_chars(ExtraCallbackChars func, gchar s8, guchar u8, gunichar u32)
{
    return func(s8, u8, u32);
}

/**
 * extra_call_callback_signed_ints:
 * @func: (scope call):
 */
gboolean
extra_call_callback_signed_ints(ExtraCallbackSignedInts func, gint x, gshort sx, glong lx, gint8 x8, gint16 x16, gint32 x32, gint64 x64)
{
    return func(x, sx, lx, x8, x16, x32, x64);
}

/**
 * extra_call_callback_unsigned_ints:
 * @func: (scope call):
 */
gboolean
extra_call_callback_unsigned_ints(ExtraCallbackUnsignedInts func, guint x, gushort sx, gulong lx, guint8 x8, guint16 x16, guint32 x32, guint64 x64)
{
    return func(x, sx, lx, x8, x16, x32, x64);
}

/**
 * extra_call_callback_floats:
 * @func: (scope call):
 */
gboolean
extra_call_callback_floats(ExtraCallbackFloats func, float f32, double f64)
{
    return func(f32, f64);
}

/**
 * extra_call_callback_const_strings_const:
 * @func: (scope call)
 * @utf8string: (type utf8)
 * @localestring: (type filename)
 */
gboolean
extra_call_callback_const_strings_const(ExtraCallbackConstStrings func, const gchar *utf8string, const gchar *localestring)
{
    return func(utf8string, localestring);
}

/**
 * extra_call_callback_const_strings:
 * @func: (scope call)
 * @utf8string: (type utf8)
 * @localestring: (type filename)
 */
gboolean
extra_call_callback_const_strings(ExtraCallbackConstStrings func, gchar *utf8string, gchar *localestring)
{
    return func(utf8string, localestring);
}
/**
 * extra_call_callback_strings:
 * @func: (scope call)
 * @utf8string: (type utf8)
 * @localestring: (type filename)
 */
gboolean
extra_call_callback_strings(ExtraCallbackStrings func, gchar *utf8string, gchar *localestring)
{
    return func(utf8string, localestring);
}

/**
 * extra_call_callback_out_signed_ints:
 * @func: (scope call):
 */
gint64
extra_call_callback_out_signed_ints(ExtraCallbackOutSignedInts func)
{
    gint s;
    gshort ss;
    glong ls;
    gint8 s8;
    gint16 s16;
    gint32 s32;
    gint64 s64;
    func(&s, &ss, &ls, &s8, &s16, &s32, &s64);
    return s + ss + ls + s8 + s16 + s32 + s64;
}

/**
 * extra_call_callback_out_unsigned_ints:
 * @func: (scope call):
 */
guint64
extra_call_callback_out_unsigned_ints(ExtraCallbackOutUnsignedInts func)
{
    guint8 u8;
    guint16 u16;
    guint32 u32;
    guint64 u64;
    func(&u8, &u16, &u32, &u64);
    return u8 + u16 + u32 + u64;
}

/**
 * extra_call_callback_out_floats:
 * @func: (scope call):
 */
gdouble
extra_call_callback_out_floats(ExtraCallbackOutFloats func)
{
    gfloat f32;
    gdouble f64;
    func(&f32, &f64);
    return f32 + f64;
}

/**
 * extra_call_callback_out_strings:
 * @func: (scope call):
 */
gboolean
extra_call_callback_out_strings(ExtraCallbackOutStrings func)
{
    gchar *utf8;
    gchar *locale;
    func(&utf8, &locale);
    if (strcmp(utf8, "foo") == 0 && strcmp(locale, "bar") == 0)
        return TRUE;
    return FALSE;
}

/**
 * extra_call_callback_pointers:
 * @func: (scope call):
 */
gboolean
extra_call_callback_pointers(ExtraCallbackPointers func, GObject *obj, gpointer ptr)
{
    return func(obj, ptr);
}

/**
 * extra_call_callback_pointer_passthrough:
 * @func: (scope call):
 */
gpointer
extra_call_callback_pointer_passthrough(ExtraCallbackPointerPassthrough func, gpointer ptr)
{
    return func(ptr);
}

/**
 * extra_call_callback_char_passthrough:
 * @func: (scope call):
 */
gchar
extra_call_callback_char_passthrough(ExtraCharCallbackChar func, gchar c)
{
    return func(c);
}

gint
integer_passthrough(gint x)
{
    return x;
}

/**
 * extra_return_callback:
 * @func: (out) (scope local):
 */
void
extra_return_callback(ExtraIntCallbackInt *func)
{
    *func = integer_passthrough;
}

/**
 * extra_skip_out:
 * @in: a number
 * @skipped: (out) (skip): hidden from bindings
 * @kept: (out): @in plus one
 *
 * Returns: (skip): always %TRUE
 */
gboolean
extra_skip_out(gint in, gint *skipped, gint *kept)
{
    *skipped = -1;
    *kept = in + 1;
    return TRUE;
}

/**
 * extra_skip_owned:
 * @str: (out) (skip) (transfer full): hidden from bindings, but owned
 *   by the caller
 *
 * Returns: (skip) (transfer full): hidden from bindings, but owned by
 *   the caller
 */
gchar *
extra_skip_owned(gchar **str)
{
    *str = g_strdup("out");
    return g_strdup("return");
}

/**
 * extra_skip_bool:
 *
 * Returns: (skip): always %TRUE
 */
gboolean
extra_skip_bool(void)
{
    return TRUE;
}

G_DEFINE_BOXED_TYPE(ExtraCursor, extra_cursor, extra_cursor_copy, extra_cursor_free)

ExtraCursor *
extra_cursor_copy(const ExtraCursor *cursor)
{
    ExtraCursor *copy = g_new(ExtraCursor, 1);
    *copy = *cursor;
    return copy;
}

void
extra_cursor_free(ExtraCursor *cursor)
{
    g_free(cursor);
}

/**
 * extra_call_callback_fill_cursor:
 * @func: (scope call): fills in a cursor that this function allocates
 * @index: passed to @func
 * @data: (out): the data @func stored in the cursor
 *
 * Returns: the index @func stored in the cursor, or -1 if it returned
 *   %FALSE
 */
gint
extra_call_callback_fill_cursor(ExtraCallbackFillCursor func, gint index, gpointer *data)
{
    ExtraCursor cursor = { -2, GINT_TO_POINTER(-2) };
    gboolean ok = func(&cursor, index);
    *data = cursor.data;
    return ok ? cursor.index : -1;
}

/**
 * extra_call_callback_advance_cursor:
 * @func: (scope call): moves a cursor in place
 * @index: where the cursor starts
 *
 * Returns: the cursor's index after @func, or -1 if it returned %FALSE
 */
gint
extra_call_callback_advance_cursor(ExtraCallbackAdvanceCursor func, gint index)
{
    ExtraCursor cursor = { index, NULL };
    return func(&cursor) ? cursor.index : -1;
}

/**
 * extra_call_callback_new_cursor:
 * @func: (scope call): returns a cursor, which this function frees
 *
 * Returns: the index of the cursor @func returned
 */
gint
extra_call_callback_new_cursor(ExtraCallbackNewCursor func)
{
    ExtraCursor *cursor = func();
    gint index = cursor->index;
    extra_cursor_free(cursor);
    return index;
}

/* Hash tables.  Keys and values that fit in a pointer are stored in
 * it, as GINT_TO_POINTER and GUINT_TO_POINTER do. */

/**
 * extra_ghashtable_uint_return:
 *
 * Returns: (element-type guint guint) (transfer container):
 */
GHashTable *
extra_ghashtable_uint_return (void)
{
  GHashTable *h = g_hash_table_new (g_direct_hash, g_direct_equal);
  g_hash_table_insert (h, GUINT_TO_POINTER (1), GUINT_TO_POINTER (3000000000u));
  g_hash_table_insert (h, GUINT_TO_POINTER (3000000000u), GUINT_TO_POINTER (2));
  return h;
}

/**
 * extra_ghashtable_small_ints_return:
 *
 * Returns: (element-type gint8 guint16) (transfer container):
 */
GHashTable *
extra_ghashtable_small_ints_return (void)
{
  GHashTable *h = g_hash_table_new (g_direct_hash, g_direct_equal);
  g_hash_table_insert (h, GINT_TO_POINTER (-5), GUINT_TO_POINTER (65535));
  g_hash_table_insert (h, GINT_TO_POINTER (100), GUINT_TO_POINTER (7));
  return h;
}

/**
 * extra_ghashtable_boolean_return:
 *
 * Returns: (element-type utf8 gboolean) (transfer container):
 */
GHashTable *
extra_ghashtable_boolean_return (void)
{
  GHashTable *h = g_hash_table_new (g_str_hash, g_str_equal);
  g_hash_table_insert (h, (gpointer) "yes", GINT_TO_POINTER (TRUE));
  g_hash_table_insert (h, (gpointer) "no", GINT_TO_POINTER (FALSE));
  return h;
}

/**
 * extra_ghashtable_unichar_return:
 *
 * Returns: (element-type gunichar utf8) (transfer container):
 */
GHashTable *
extra_ghashtable_unichar_return (void)
{
  GHashTable *h = g_hash_table_new (g_direct_hash, g_direct_equal);
  g_hash_table_insert (h, GUINT_TO_POINTER (0x2665), (gpointer) "heart");
  g_hash_table_insert (h, GUINT_TO_POINTER ('a'), (gpointer) "a");
  return h;
}

/**
 * extra_ghashtable_enum_return:
 *
 * Returns: (element-type utf8 ExtraColor) (transfer container):
 */
GHashTable *
extra_ghashtable_enum_return (void)
{
  GHashTable *h = g_hash_table_new (g_str_hash, g_str_equal);
  g_hash_table_insert (h, (gpointer) "sky", GINT_TO_POINTER (EXTRA_COLOR_BLUE));
  g_hash_table_insert (h, (gpointer) "grass", GINT_TO_POINTER (EXTRA_COLOR_GREEN));
  return h;
}

/**
 * extra_ghashtable_flags_return:
 *
 * Returns: (element-type utf8 ExtraStyle) (transfer container):
 */
GHashTable *
extra_ghashtable_flags_return (void)
{
  GHashTable *h = g_hash_table_new (g_str_hash, g_str_equal);
  g_hash_table_insert (h, (gpointer) "loud",
                       GUINT_TO_POINTER (EXTRA_STYLE_BOLD | EXTRA_STYLE_UNDERLINE));
  g_hash_table_insert (h, (gpointer) "plain", GUINT_TO_POINTER (0));
  return h;
}

/**
 * extra_ghashtable_uint_in:
 * @h: (element-type guint guint) (transfer none):
 *
 * Returns: whether @h is {1: 3000000000, 3000000000: 2}
 */
gboolean
extra_ghashtable_uint_in (GHashTable *h)
{
  return (g_hash_table_size (h) == 2
          && GPOINTER_TO_UINT (g_hash_table_lookup (h, GUINT_TO_POINTER (1))) == 3000000000u
          && GPOINTER_TO_UINT (g_hash_table_lookup (h, GUINT_TO_POINTER (3000000000u))) == 2);
}

/**
 * extra_ghashtable_small_ints_in:
 * @h: (element-type gint8 guint8) (transfer none):
 *
 * Returns: whether @h is {-5: 200, 100: 7}
 */
gboolean
extra_ghashtable_small_ints_in (GHashTable *h)
{
  return (g_hash_table_size (h) == 2
          && GPOINTER_TO_UINT (g_hash_table_lookup (h, GINT_TO_POINTER (-5))) == 200
          && GPOINTER_TO_UINT (g_hash_table_lookup (h, GINT_TO_POINTER (100))) == 7);
}

/**
 * extra_ghashtable_boolean_in:
 * @h: (element-type utf8 gboolean) (transfer none):
 *
 * Returns: whether @h is {"yes": TRUE, "no": FALSE}
 */
gboolean
extra_ghashtable_boolean_in (GHashTable *h)
{
  gpointer value;
  return (g_hash_table_size (h) == 2
          && g_hash_table_lookup_extended (h, "no", NULL, &value) && value == GINT_TO_POINTER (FALSE)
          && GPOINTER_TO_INT (g_hash_table_lookup (h, "yes")) == TRUE);
}

/**
 * extra_ghashtable_enum_flags_in:
 * @colors: (element-type ExtraColor utf8) (transfer none):
 * @styles: (element-type utf8 ExtraStyle) (transfer none):
 *
 * Returns: whether @colors is {BLUE: "sky"} and @styles is {"loud": BOLD|UNDERLINE}
 */
gboolean
extra_ghashtable_enum_flags_in (GHashTable *colors, GHashTable *styles)
{
  return (g_hash_table_size (colors) == 1
          && g_strcmp0 (g_hash_table_lookup (colors, GINT_TO_POINTER (EXTRA_COLOR_BLUE)), "sky") == 0
          && g_hash_table_size (styles) == 1
          && GPOINTER_TO_UINT (g_hash_table_lookup (styles, "loud"))
             == (EXTRA_STYLE_BOLD | EXTRA_STYLE_UNDERLINE));
}

/**
 * extra_ghashtable_uint64_keys_in:
 * @h: (element-type guint64 utf8) (transfer none):
 *
 * Returns: whether @h is {2^40: "big"}, with keys stored by reference
 */
gboolean
extra_ghashtable_uint64_keys_in (GHashTable *h)
{
  guint64 key = G_GUINT64_CONSTANT (1) << 40;
  return (g_hash_table_size (h) == 1
          && g_strcmp0 (g_hash_table_lookup (h, &key), "big") == 0);
}

/**
 * extra_ghashtable_float_keys_in:
 * @h: (element-type gfloat utf8) (transfer none):
 *
 * Returns: whether @h is {1.5: "one and a half", -2.25: "minus"}, with
 * keys stored by reference
 */
gboolean
extra_ghashtable_float_keys_in (GHashTable *h)
{
  /* Lookups use the table's own hash and equality functions, which
   * are given pointers to floats. */
  struct { float key; guint32 after; } a = { 1.5f, 0xdeadbeef }, b = { -2.25f, 0x12345678 };
  return (g_hash_table_size (h) == 2
          && g_strcmp0 (g_hash_table_lookup (h, &a.key), "one and a half") == 0
          && g_strcmp0 (g_hash_table_lookup (h, &b.key), "minus") == 0);
}

/**
 * extra_ghashtable_object_full_in:
 * @h: (element-type utf8 GObject) (transfer full):
 *
 * Returns: the number of entries in @h, which it releases
 */
guint
extra_ghashtable_object_full_in (GHashTable *h)
{
  guint n = g_hash_table_size (h);
  g_hash_table_unref (h);
  return n;
}

/**
 * extra_ghashtable_object_none_in:
 * @h: (element-type utf8 GObject) (transfer none):
 *
 * Returns: the number of entries in @h
 */
guint
extra_ghashtable_object_none_in (GHashTable *h)
{
  return g_hash_table_size (h);
}

/**
 * extra_ghashtable_object_return:
 *
 * Returns: (element-type utf8 GObject) (transfer container): a table
 * whose value is an object it keeps
 */
GHashTable *
extra_ghashtable_object_return (void)
{
  static GObject *object = NULL;
  GHashTable *h = g_hash_table_new (g_str_hash, g_str_equal);
  if (object == NULL)
    object = g_object_new (G_TYPE_OBJECT, NULL);
  g_hash_table_insert (h, (gpointer) "obj", object);
  return h;
}

/* Functions that return NULL, or leave an output NULL, although their
 * annotations don't say they may. */

/**
 * extra_variant_return_null:
 *
 * Returns: (transfer none):
 */
GVariant *
extra_variant_return_null (void)
{
  return NULL;
}

/**
 * extra_interface_return_null:
 *
 * Returns: (transfer none):
 */
GTypePlugin *
extra_interface_return_null (void)
{
  return NULL;
}

/**
 * extra_object_return_null:
 *
 * Returns: (transfer none):
 */
GObject *
extra_object_return_null (void)
{
  return NULL;
}

/**
 * extra_object_out_null:
 * @object: (out) (transfer none):
 *
 * Returns: %FALSE
 */
gboolean
extra_object_out_null (GObject **object)
{
  *object = NULL;
  return FALSE;
}

/**
 * extra_return_null_callback:
 * @func: (out) (scope local):
 */
void
extra_return_null_callback (ExtraIntCallbackInt *func)
{
  *func = NULL;
}

static ExtraIntCallbackInt stored_callback = NULL;

/**
 * extra_store_async_callback:
 * @func: (scope async): called once by extra_run_stored_callback()
 */
void
extra_store_async_callback (ExtraIntCallbackInt func)
{
    stored_callback = func;
}

/**
 * extra_store_forever_callback:
 * @func: (scope forever): called by extra_run_stored_callback()
 */
void
extra_store_forever_callback (ExtraIntCallbackInt func)
{
    stored_callback = func;
}

/**
 * extra_run_stored_callback:
 * @x: its argument
 *
 * Calls and forgets the stored callback.
 *
 * Returns: what it returns, or -1 when there is none
 */
gint
extra_run_stored_callback (gint x)
{
    ExtraIntCallbackInt func = stored_callback;
    stored_callback = NULL;
    if (func == NULL)
        return -1;
    return func (x);
}

static ExtraIntCallbackIntData notified_func = NULL;
static gpointer notified_data = NULL;
static GDestroyNotify notified_destroy = NULL;
static gpointer notified_data_seen = NULL;

/**
 * extra_store_notified_callback:
 * @func: (scope notified) (closure data) (destroy destroy): a callback
 * @data: (nullable): its user data
 * @destroy: (nullable): called by extra_release_notified_callback()
 */
void
extra_store_notified_callback (ExtraIntCallbackIntData func, gpointer data, GDestroyNotify destroy)
{
    extra_release_notified_callback ();
    notified_func = func;
    notified_data = data;
    notified_destroy = destroy;
}

/**
 * extra_run_notified_callback:
 * @x: its argument
 *
 * Returns: what the stored callback returns, or -1 when there is none
 */
gint
extra_run_notified_callback (gint x)
{
    if (notified_func == NULL)
        return -1;
    return notified_func (x, notified_data);
}

/**
 * extra_release_notified_callback:
 *
 * Calls the stored callback's destroy notify and forgets it.
 */
void
extra_release_notified_callback (void)
{
    GDestroyNotify destroy = notified_destroy;
    gpointer data = notified_data;
    notified_func = NULL;
    notified_data = NULL;
    notified_destroy = NULL;
    if (destroy != NULL)
        destroy (data);
}

static guint array_elements_cleared = 0;

static void
count_cleared (gpointer p)
{
    (void) p;
    array_elements_cleared++;
}

/**
 * extra_garray_watch_none:
 * @a: (element-type gint) (transfer none):
 *
 * Has extra_array_elements_cleared() count @a's elements when it is
 * freed.
 *
 * Returns: its length
 */
guint
extra_garray_watch_none (GArray *a)
{
    g_array_set_clear_func (a, count_cleared);
    return a->len;
}

/**
 * extra_gptrarray_watch_none:
 * @a: (element-type utf8) (transfer none):
 *
 * Has extra_array_elements_cleared() count @a's elements when it is
 * freed.
 *
 * Returns: its length
 */
guint
extra_gptrarray_watch_none (GPtrArray *a)
{
    g_ptr_array_set_free_func (a, count_cleared);
    return a->len;
}

/**
 * extra_gbytearray_watch_none:
 * @a: (transfer none):
 *
 * Has extra_array_elements_cleared() count @a's bytes when it is
 * freed.
 *
 * Returns: its length
 */
guint
extra_gbytearray_watch_none (GByteArray *a)
{
    /* A GByteArray is a GArray of bytes. */
    g_array_set_clear_func ((GArray *) a, count_cleared);
    return a->len;
}

/**
 * extra_array_elements_cleared:
 *
 * Returns: how many elements of watched arrays were freed since the
 * last call
 */
guint
extra_array_elements_cleared (void)
{
    guint n = array_elements_cleared;
    array_elements_cleared = 0;
    return n;
}

/**
 * extra_garray_object_none_in:
 * @a: (element-type GObject) (transfer none):
 *
 * Returns: its length
 */
guint
extra_garray_object_none_in (GArray *a)
{
    return a->len;
}

/**
 * extra_garray_object_container_in:
 * @a: (element-type GObject) (transfer container):
 *
 * Returns: its length, after freeing it but not its elements
 */
guint
extra_garray_object_container_in (GArray *a)
{
    guint n = a->len;
    g_array_unref (a);
    return n;
}

/**
 * extra_garray_object_full_in:
 * @a: (element-type GObject) (transfer full):
 *
 * Returns: its length, after freeing it and its elements
 */
guint
extra_garray_object_full_in (GArray *a)
{
    guint n = a->len;
    for (guint i = 0; i < n; i++)
        g_object_unref (g_array_index (a, GObject *, i));
    g_array_unref (a);
    return n;
}

/**
 * extra_gptrarray_object_none_in:
 * @a: (element-type GObject) (transfer none):
 *
 * Returns: its length
 */
guint
extra_gptrarray_object_none_in (GPtrArray *a)
{
    return a->len;
}

/**
 * extra_gptrarray_object_container_in:
 * @a: (element-type GObject) (transfer container):
 *
 * Returns: its length, after freeing it but not its elements
 */
guint
extra_gptrarray_object_container_in (GPtrArray *a)
{
    guint n = a->len;
    g_ptr_array_unref (a);
    return n;
}

/**
 * extra_gptrarray_object_full_in:
 * @a: (element-type GObject) (transfer full):
 *
 * Returns: its length, after freeing it and its elements
 */
guint
extra_gptrarray_object_full_in (GPtrArray *a)
{
    guint n = a->len;
    for (guint i = 0; i < n; i++)
        g_object_unref (g_ptr_array_index (a, i));
    g_ptr_array_unref (a);
    return n;
}

/**
 * extra_object_array_none_in:
 * @objects: (array length=n) (element-type GObject) (transfer none):
 * @n: the number of objects
 *
 * Returns: how many of @objects are objects
 */
gsize
extra_object_array_none_in (GObject **objects, gsize n)
{
    gsize count = 0;
    for (gsize i = 0; i < n; i++)
        if (G_IS_OBJECT (objects[i]))
            count++;
    return count;
}

/**
 * extra_object_array_full_in:
 * @objects: (array length=n) (element-type GObject) (transfer full):
 * @n: the number of objects
 *
 * Returns: how many of @objects are objects, after releasing them
 */
gsize
extra_object_array_full_in (GObject **objects, gsize n)
{
    gsize count = extra_object_array_none_in (objects, n);
    for (gsize i = 0; i < n; i++)
        g_object_unref (objects[i]);
    g_free (objects);
    return count;
}

static gint counted_live = 0;

G_DEFINE_BOXED_TYPE(ExtraCounted, extra_counted, extra_counted_copy, extra_counted_free)

/**
 * extra_counted_new:
 * @value: its value
 *
 * Returns: (transfer full): a new #ExtraCounted
 */
ExtraCounted *
extra_counted_new (gint value)
{
    ExtraCounted *counted = g_new (ExtraCounted, 1);
    counted->value = value;
    counted_live++;
    return counted;
}

/**
 * extra_counted_copy:
 * @counted: an #ExtraCounted
 *
 * Returns: (transfer full): a copy of @counted
 */
ExtraCounted *
extra_counted_copy (const ExtraCounted *counted)
{
    return extra_counted_new (counted->value);
}

/**
 * extra_counted_free:
 * @counted: an #ExtraCounted
 */
void
extra_counted_free (ExtraCounted *counted)
{
    counted_live--;
    g_free (counted);
}

/**
 * extra_counted_live:
 *
 * Returns: how many #ExtraCounted exist
 */
gint
extra_counted_live (void)
{
    return counted_live;
}

/**
 * extra_ghashtable_counted_none_in:
 * @h: (element-type utf8 ExtraCounted) (transfer none):
 *
 * Returns: the number of entries in @h
 */
guint
extra_ghashtable_counted_none_in (GHashTable *h)
{
    return g_hash_table_size (h);
}

/**
 * extra_ghashtable_counted_container_in:
 * @h: (element-type utf8 ExtraCounted) (transfer container):
 *
 * Returns: the number of entries in @h, which it releases
 */
guint
extra_ghashtable_counted_container_in (GHashTable *h)
{
    guint n = g_hash_table_size (h);
    g_hash_table_unref (h);
    return n;
}

/**
 * extra_ghashtable_counted_full_in:
 * @h: (element-type utf8 ExtraCounted) (transfer full):
 *
 * Returns: the number of entries in @h, which it releases
 */
guint
extra_ghashtable_counted_full_in (GHashTable *h)
{
    guint n = g_hash_table_size (h);
    g_hash_table_unref (h);
    return n;
}

static GHashTable *kept_table = NULL;

/**
 * extra_ghashtable_counted_keep:
 * @h: (element-type utf8 ExtraCounted) (transfer full): kept until
 *   the next call
 */
void
extra_ghashtable_counted_keep (GHashTable *h)
{
    if (kept_table != NULL)
        g_hash_table_unref (kept_table);
    kept_table = h;
}

/**
 * extra_ghashtable_counted_kept_value:
 * @key: a key of the kept table
 *
 * Returns: its value's value, or -1
 */
gint
extra_ghashtable_counted_kept_value (const gchar *key)
{
    ExtraCounted *counted;
    if (kept_table == NULL)
        return -1;
    counted = g_hash_table_lookup (kept_table, key);
    return counted ? counted->value : -1;
}

static GHashTable *kept_variants = NULL;

/**
 * extra_ghashtable_variant_keep:
 * @h: (element-type utf8 GVariant) (transfer full): kept until the
 *   next call
 */
void
extra_ghashtable_variant_keep (GHashTable *h)
{
    if (kept_variants != NULL)
        g_hash_table_unref (kept_variants);
    kept_variants = h;
}

/**
 * extra_ghashtable_variant_kept_value:
 * @key: a key of the kept table
 *
 * Returns: its value, an int32 variant, or -1
 */
gint
extra_ghashtable_variant_kept_value (const gchar *key)
{
    GVariant *v;
    if (kept_variants == NULL)
        return -1;
    v = g_hash_table_lookup (kept_variants, key);
    if (v == NULL || !g_variant_is_of_type (v, G_VARIANT_TYPE_INT32))
        return -1;
    return g_variant_get_int32 (v);
}

/**
 * extra_variant_full_in:
 * @v: (transfer full): an int32 variant, which it releases
 *
 * Returns: its value
 */
gint
extra_variant_full_in (GVariant *v)
{
    gint n = g_variant_get_int32 (v);
    g_variant_unref (v);
    return n;
}

static GHashTable *counted_none_table = NULL;
static ExtraCounted *counted_container_value = NULL;

/**
 * extra_ghashtable_counted_none_return:
 *
 * Returns: (element-type utf8 ExtraCounted) (transfer none): a table
 * that it keeps, whose value has value 1
 */
GHashTable *
extra_ghashtable_counted_none_return (void)
{
    if (counted_none_table == NULL) {
        counted_none_table = g_hash_table_new_full (g_str_hash, g_str_equal, NULL,
                                                    (GDestroyNotify) extra_counted_free);
        g_hash_table_insert (counted_none_table, "x", extra_counted_new (1));
    }
    return counted_none_table;
}

/**
 * extra_ghashtable_counted_container_return:
 *
 * Returns: (element-type utf8 ExtraCounted) (transfer container): a
 * new table whose value, with value 2, it keeps
 */
GHashTable *
extra_ghashtable_counted_container_return (void)
{
    GHashTable *h = g_hash_table_new (g_str_hash, g_str_equal);
    if (counted_container_value == NULL)
        counted_container_value = extra_counted_new (2);
    g_hash_table_insert (h, "x", counted_container_value);
    return h;
}

/**
 * extra_ghashtable_counted_full_return:
 *
 * Returns: (element-type utf8 ExtraCounted) (transfer full): a new
 * table that frees its value, with value 3
 */
GHashTable *
extra_ghashtable_counted_full_return (void)
{
    GHashTable *h = g_hash_table_new_full (g_str_hash, g_str_equal, NULL,
                                           (GDestroyNotify) extra_counted_free);
    g_hash_table_insert (h, "x", extra_counted_new (3));
    return h;
}

/**
 * extra_uint8_array_container_in:
 * @bytes: (array length=n) (transfer container): which it frees
 * @n: the number of bytes
 *
 * Returns: their sum
 */
guint
extra_uint8_array_container_in (guint8 *bytes, gsize n)
{
    guint sum = 0;
    for (gsize i = 0; i < n; i++)
        sum += bytes[i];
    g_free (bytes);
    return sum;
}

/**
 * extra_take_object_then_int:
 * @object: (transfer full): which it releases
 * @n: a number
 *
 * Returns: @n
 */
gint
extra_take_object_then_int (GObject *object, gint n)
{
    g_object_unref (object);
    return n;
}

/**
 * extra_take_counted_then_int:
 * @counted: (transfer full): which it frees
 * @n: a number
 *
 * Returns: @n
 */
gint
extra_take_counted_then_int (ExtraCounted *counted, gint n)
{
    extra_counted_free (counted);
    return n;
}

/**
 * extra_take_table_then_int:
 * @h: (element-type utf8 ExtraCounted) (transfer full): which it frees
 * @n: a number
 *
 * Returns: @n
 */
gint
extra_take_table_then_int (GHashTable *h, gint n)
{
    g_hash_table_unref (h);
    return n;
}

/**
 * extra_store_async_callback_then_int:
 * @func: (scope async): called once by extra_run_stored_callback()
 * @n: a number
 *
 * Returns: @n
 */
gint
extra_store_async_callback_then_int (ExtraIntCallbackInt func, gint n)
{
    stored_callback = func;
    return n;
}

G_DEFINE_INTERFACE (ExtraLabeled, extra_labeled, G_TYPE_OBJECT)

static void
extra_labeled_default_init (ExtraLabeledInterface *iface)
{
    g_object_interface_install_property (iface,
                                         g_param_spec_string ("label", "label", "its label",
                                                              "none", G_PARAM_READWRITE));
}

/**
 * extra_labeled_get_label:
 * @self: an #ExtraLabeled
 *
 * Returns: (transfer full): its label, read with g_object_get()
 */
gchar *
extra_labeled_get_label (ExtraLabeled *self)
{
    gchar *label = NULL;
    g_object_get (self, "label", &label, NULL);
    return label;
}

G_DEFINE_TYPE (ExtraEmitter, extra_emitter, G_TYPE_OBJECT)

static guint emitter_signals[3];

/**
 * ExtraEmitter::strings:
 * @self: the emitter
 * @strings: (array length=n) (element-type utf8): some strings
 * @n: how many
 *
 * Returns: the handler's count of them
 */

/**
 * ExtraEmitter::objects:
 * @self: the emitter
 * @objects: (array length=n) (element-type GObject): some objects
 * @n: how many
 *
 * Returns: the handler's count of them
 */

/**
 * ExtraEmitter::out:
 * @self: the emitter
 * @x: (out) (type gint): set by the handler
 *
 * Returns: %TRUE if the handler set @x
 */

static void
extra_emitter_class_init (ExtraEmitterClass *klass)
{
    emitter_signals[0] =
        g_signal_new ("strings", G_TYPE_FROM_CLASS (klass), G_SIGNAL_RUN_LAST, 0, NULL, NULL,
                      NULL, G_TYPE_INT, 2, G_TYPE_POINTER, G_TYPE_INT);
    emitter_signals[1] =
        g_signal_new ("objects", G_TYPE_FROM_CLASS (klass), G_SIGNAL_RUN_LAST, 0, NULL, NULL,
                      NULL, G_TYPE_INT, 2, G_TYPE_POINTER, G_TYPE_INT);
    emitter_signals[2] =
        g_signal_new ("out", G_TYPE_FROM_CLASS (klass), G_SIGNAL_RUN_LAST, 0, NULL, NULL,
                      NULL, G_TYPE_BOOLEAN, 1, G_TYPE_POINTER);
}

static void
extra_emitter_init (ExtraEmitter *self)
{
    (void) self;
}

/**
 * extra_emitter_new:
 *
 * Returns: (transfer full): a new #ExtraEmitter
 */
ExtraEmitter *
extra_emitter_new (void)
{
    return g_object_new (extra_emitter_get_type (), NULL);
}

/**
 * extra_emitter_emit_strings:
 * @self: an #ExtraEmitter
 *
 * Emits #ExtraEmitter::strings with "one", "two" and "three".
 *
 * Returns: what the handler returns
 */
gint
extra_emitter_emit_strings (ExtraEmitter *self)
{
    const gchar *strings[] = { "one", "two", "three" };
    gint result = -1;
    g_signal_emit (self, emitter_signals[0], 0, strings, 3, &result);
    return result;
}

/**
 * extra_emitter_emit_objects:
 * @self: an #ExtraEmitter
 *
 * Emits #ExtraEmitter::objects with itself, twice.
 *
 * Returns: what the handler returns
 */
gint
extra_emitter_emit_objects (ExtraEmitter *self)
{
    GObject *objects[] = { G_OBJECT (self), G_OBJECT (self) };
    gint result = -1;
    g_signal_emit (self, emitter_signals[1], 0, objects, 2, &result);
    return result;
}

/**
 * extra_emitter_emit_out:
 * @self: an #ExtraEmitter
 *
 * Emits #ExtraEmitter::out.
 *
 * Returns: the value the handler set, or -1 if it didn't
 */
gint
extra_emitter_emit_out (ExtraEmitter *self)
{
    gint x = -1;
    gboolean set = FALSE;
    g_signal_emit (self, emitter_signals[2], 0, &x, &set);
    return set ? x : -1;
}

/**
 * extra_object_array_container_return:
 * @object: an object
 * @n: (out): the length of the array
 *
 * Returns: (array length=n) (element-type GObject) (transfer container):
 * @object, twice
 */
GObject **
extra_object_array_container_return (GObject *object, gsize *n)
{
    GObject **objects = g_new (GObject *, 2);
    objects[0] = object;
    objects[1] = object;
    *n = 2;
    return objects;
}

/**
 * extra_variant_nullable_in:
 * @v: (nullable): a variant, or %NULL
 *
 * Returns: whether @v is %NULL
 */
gboolean
extra_variant_nullable_in (GVariant *v)
{
    return v == NULL;
}

/**
 * extra_variant_in:
 * @v: a variant
 *
 * Returns: whether @v is %NULL
 */
gboolean
extra_variant_in (GVariant *v)
{
    return v == NULL;
}

/**
 * extra_fail_with_io_error:
 * @code: a #GIOErrorEnum
 * @error: set to a #G_IO_ERROR with @code
 *
 * Returns: %FALSE
 */
gboolean
extra_fail_with_io_error (gint code, GError **error)
{
    g_set_error (error, g_quark_from_static_string ("g-io-error-quark"), code, "failed with %d", code);
    return FALSE;
}

/**
 * extra_call_throwing_callback:
 * @func: (scope call): a callback that may fail
 * @domain: (out) (transfer full) (nullable): the domain of its error
 * @code: (out): the code of its error
 *
 * Returns: whether @func succeeded
 */
gboolean
extra_call_throwing_callback (ExtraThrowingCallback func, gchar **domain, gint *code)
{
    GError *error = NULL;
    gboolean ok = func (&error);
    *domain = error ? g_strdup (g_quark_to_string (error->domain)) : NULL;
    *code = error ? error->code : 0;
    g_clear_error (&error);
    return ok;
}

/**
 * extra_gtype_array_return:
 * @n: (out): the length of the array
 *
 * Returns: (array length=n) (transfer full): #G_TYPE_INT, #G_TYPE_STRING
 * and #G_TYPE_OBJECT
 */
GType *
extra_gtype_array_return (guint *n)
{
    GType *types = g_new (GType, 3);
    types[0] = G_TYPE_INT;
    types[1] = G_TYPE_STRING;
    types[2] = G_TYPE_OBJECT;
    *n = 3;
    return types;
}

/**
 * extra_param_array_names:
 * @specs: (array length=n): param specs
 * @n: how many
 *
 * Returns: (transfer full): their names, separated by spaces
 */
gchar *
extra_param_array_names (GParamSpec **specs, gsize n)
{
    GString *names = g_string_new (NULL);
    for (gsize i = 0; i < n; i++)
        g_string_append_printf (names, "%s%s", i ? " " : "", g_param_spec_get_name (specs[i]));
    return g_string_free (names, FALSE);
}

/**
 * extra_param_array_return:
 * @n: (out): the length of the array
 *
 * Returns: (array length=n) (transfer container): two param specs,
 * named "first" and "second", that it keeps
 */
GParamSpec **
extra_param_array_return (gsize *n)
{
    static GParamSpec *kept[2] = { NULL, NULL };
    GParamSpec **specs = g_new (GParamSpec *, 2);
    if (kept[0] == NULL) {
        kept[0] = g_param_spec_ref_sink (g_param_spec_int ("first", NULL, NULL, 0, 1, 0, G_PARAM_READWRITE));
        kept[1] = g_param_spec_ref_sink (g_param_spec_int ("second", NULL, NULL, 0, 1, 0, G_PARAM_READWRITE));
    }
    specs[0] = kept[0];
    specs[1] = kept[1];
    *n = 2;
    return specs;
}

/**
 * extra_nullable_labeled_in:
 * @labeled: (nullable): an #ExtraLabeled, or %NULL
 *
 * Returns: whether @labeled is %NULL
 */
gboolean
extra_nullable_labeled_in (ExtraLabeled *labeled)
{
    return labeled == NULL;
}

/**
 * extra_nullable_counted_in:
 * @counted: (nullable): an #ExtraCounted, or %NULL
 *
 * Returns: its value, or -1 for %NULL
 */
gint
extra_nullable_counted_in (ExtraCounted *counted)
{
    return counted ? counted->value : -1;
}

/**
 * extra_counted_array_sum:
 * @counted: (array length=n): some #ExtraCounted
 * @n: how many
 *
 * Returns: the sum of their values
 */
gint
extra_counted_array_sum (ExtraCounted **counted, gsize n)
{
    gint sum = 0;
    for (gsize i = 0; i < n; i++)
        sum += counted[i]->value;
    return sum;
}

static ExtraIntCallbackIntData two_first = NULL, two_second = NULL;
static gpointer two_data = NULL;
static GDestroyNotify two_destroy = NULL;

/**
 * extra_store_two_notified_callbacks:
 * @first: (scope notified) (closure data) (destroy destroy): a callback
 * @second: (scope notified) (closure data) (destroy destroy): another
 * @data: their user data
 * @destroy: called once for both by
 *   extra_release_two_notified_callbacks()
 */
void
extra_store_two_notified_callbacks (ExtraIntCallbackIntData first, ExtraIntCallbackIntData second,
                                    gpointer data, GDestroyNotify destroy)
{
    extra_release_two_notified_callbacks ();
    two_first = first;
    two_second = second;
    two_data = data;
    two_destroy = destroy;
}

/**
 * extra_run_two_notified_callbacks:
 * @x: their argument
 * @first: (out): what the first returns
 * @second: (out): what the second returns
 */
void
extra_run_two_notified_callbacks (gint x, gint *first, gint *second)
{
    *first = two_first ? two_first (x, two_data) : -1;
    *second = two_second ? two_second (x, two_data) : -1;
}

/**
 * extra_release_two_notified_callbacks:
 *
 * Calls their destroy notify, once, and forgets them.
 */
void
extra_release_two_notified_callbacks (void)
{
    GDestroyNotify destroy = two_destroy;
    gpointer data = two_data;
    two_first = two_second = NULL;
    two_data = NULL;
    two_destroy = NULL;
    if (destroy != NULL)
        destroy (data);
}

/**
 * extra_call_labeled_callback:
 * @func: (scope call): returns an #ExtraLabeled
 *
 * Returns: (transfer full): the label of what @func returns
 */
gchar *
extra_call_labeled_callback (ExtraLabeledCallback func)
{
    ExtraLabeled *labeled = func ();
    return labeled ? extra_labeled_get_label (labeled) : g_strdup ("none");
}

/**
 * extra_call_variant_callback:
 * @func: (scope call): returns an int32 variant
 *
 * Returns: its value
 */
gint
extra_call_variant_callback (ExtraVariantCallback func)
{
    GVariant *v = func ();
    return v ? g_variant_get_int32 (v) : -1;
}

typedef struct
{
  GObject *object;
  gint n_times;
} RefUnrefData;

static gpointer
ref_unref_thread (gpointer data)
{
  RefUnrefData *d = data;
  for (gint i = 0; i < d->n_times; i++)
    {
      g_object_ref (d->object);
      g_object_unref (d->object);
    }
  return NULL;
}

/**
 * extra_object_ref_unref_in_threads:
 * @object: an object
 * @n_threads: how many threads
 * @n_times: how many times each thread takes and drops a reference
 *
 * Takes and drops references to @object in @n_threads threads at once,
 * and waits for them.
 */
void
extra_object_ref_unref_in_threads (GObject *object, gint n_threads, gint n_times)
{
  RefUnrefData d = { object, n_times };
  GThread **threads = g_new (GThread *, n_threads);
  /* When only a toggle reference holds OBJECT, references taken and
     dropped in several threads cross from 1 to 2 and back many times,
     and the toggle notifications for them race. */
  for (gint i = 0; i < n_threads; i++)
    threads[i] = g_thread_new ("ref-unref", ref_unref_thread, &d);
  for (gint i = 0; i < n_threads; i++)
    g_thread_join (threads[i]);
  g_free (threads);
}

typedef struct
{
  GObject *object;
  const gchar *signal;
  gulong handler;
} ThreadSignalData;

static gpointer
emit_thread (gpointer data)
{
  ThreadSignalData *d = data;
  g_signal_emit_by_name (d->object, d->signal);
  return NULL;
}

static gpointer
disconnect_thread (gpointer data)
{
  ThreadSignalData *d = data;
  g_signal_handler_disconnect (d->object, d->handler);
  return NULL;
}

/**
 * extra_emit_in_thread:
 * @object: an object
 * @signal: the name of a signal of @object that takes no arguments
 *
 * Emits @signal in a thread of GLib's, and waits for it.
 */
void
extra_emit_in_thread (GObject *object, const gchar *signal)
{
  ThreadSignalData d = { object, signal, 0 };
  g_thread_join (g_thread_new ("emit", emit_thread, &d));
}

/**
 * extra_disconnect_in_thread:
 * @object: an object
 * @handler: the id of a handler connected to @object
 *
 * Disconnects @handler in a thread of GLib's, and waits for it.
 */
void
extra_disconnect_in_thread (GObject *object, gulong handler)
{
  ThreadSignalData d = { object, NULL, handler };
  g_thread_join (g_thread_new ("disconnect", disconnect_thread, &d));
}

/**
 * extra_call_boolean_out_callback:
 * @func: (scope call): a callback
 *
 * Returns: what @func stores in its output, which starts as %TRUE
 */
gboolean
extra_call_boolean_out_callback (ExtraBooleanOutCallback func)
{
  gboolean out = TRUE;
  func (&out);
  return out;
}

/**
 * extra_count_object_types:
 * @types: (array length=n_types): types
 * @n_types: how many
 *
 * Returns: how many of @types are object types
 */
gsize
extra_count_object_types (const GType *types, gsize n_types)
{
  gsize n = 0;
  for (gsize i = 0; i < n_types; i++)
    if (g_type_is_a (types[i], G_TYPE_OBJECT))
      n++;
  return n;
}

/**
 * extra_unmarked_null_string_return:
 *
 * Returns: (transfer none): NULL, though not marked as nullable
 */
const gchar *
extra_unmarked_null_string_return (void)
{
  return NULL;
}

#define EXTRA_BIG_ARRAY 4096

/**
 * extra_int_array_container_return:
 * @length: (out):
 *
 * Returns: (array length=length) (transfer container): a large array of zeros
 */
gint *
extra_int_array_container_return (gint *length)
{
  *length = EXTRA_BIG_ARRAY;
  return g_new0 (gint, EXTRA_BIG_ARRAY);
}

/**
 * extra_boolean_array_container_return:
 * @length: (out):
 *
 * Returns: (array length=length) (transfer container): a large array of FALSE
 */
gboolean *
extra_boolean_array_container_return (gint *length)
{
  *length = EXTRA_BIG_ARRAY;
  return g_new0 (gboolean, EXTRA_BIG_ARRAY);
}

/**
 * extra_empty_int_array_full_return:
 * @length: (out):
 *
 * Returns: (array length=length) (transfer full): an empty array, in a
 *   large allocation
 */
gint *
extra_empty_int_array_full_return (gint *length)
{
  *length = 0;
  return g_new0 (gint, EXTRA_BIG_ARRAY);
}

/**
 * extra_int_array_full_return:
 * @length: (out):
 *
 * Returns: (array length=length) (transfer full): a large array of zeros
 */
gint *
extra_int_array_full_return (gint *length)
{
  *length = EXTRA_BIG_ARRAY;
  return g_new0 (gint, EXTRA_BIG_ARRAY);
}

/**
 * extra_object_garray_full_return:
 *
 * Returns: (element-type GObject) (transfer full): an array of one new
 *   object, whose only reference the array gives
 */
GArray *
extra_object_garray_full_return (void)
{
  GArray *array = g_array_new (FALSE, FALSE, sizeof (GObject *));
  GObject *object = g_object_new (G_TYPE_OBJECT, NULL);
  g_array_append_val (array, object);
  return array;
}

/**
 * extra_call_string_return_callback:
 * @func: (scope call): a callback
 * @n_times: how many times to call it
 *
 * Returns: the total length of what @func returned
 */
gsize
extra_call_string_return_callback (ExtraStringReturnCallback func, gint n_times)
{
  gsize total = 0;
  for (gint i = 0; i < n_times; i++)
    total += strlen (func ());
  return total;
}

/**
 * extra_object_return_callback_survives:
 * @func: (scope call): returns an object with transfer none
 * @meanwhile: (scope call): called while the object is borrowed
 *
 * Returns: whether the object @func returned still exists after
 *   @meanwhile, which may collect garbage
 */
gboolean
extra_object_return_callback_survives (ExtraObjectReturnCallback func, ExtraVoidCallback meanwhile)
{
  GObject *object = func ();
  g_object_add_weak_pointer (object, (gpointer *) &object);
  meanwhile ();
  if (object == NULL)
    return FALSE;
  g_object_remove_weak_pointer (object, (gpointer *) &object);
  return TRUE;
}

/**
 * extra_fail_after_output:
 * @out: (out) (transfer full): set to a large string before failing
 * @error: a #GError
 *
 * Returns: %FALSE, always failing
 */
gboolean
extra_fail_after_output (gchar **out, GError **error)
{
  *out = g_strnfill (16384, 'x');
  g_set_error (error, G_FILE_ERROR, G_FILE_ERROR_FAILED, "failed after setting the output");
  return FALSE;
}
