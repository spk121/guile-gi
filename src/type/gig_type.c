// Copyright (C) 2018, 2019, 2020, 2021, 2022 Michael L. Gran

// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.

// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.

// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.

#include <stdbool.h>
#include <assert.h>
#include <stdio.h>
#include <inttypes.h>
#include <libguile.h>
#include <girepository.h>
#include <ffi.h>
#include "gig_type_priv.h"
#include "gig_boxed.h"

// In C, a GType is an integer.  It is an integer ID that maps to a
// type of GObject.

// If Guile-GI does its job well, the users will never need to concern
// themselves with these integers, and instead just use Guile types
// created from them.

// For most of the GType integer IDs, the ID is associated with a
// GObject struct type, union type, or object type.  For those IDs
// that indicate a GObject struct, union, or object type, we make a
// Guile foreign object type.  For example, if, for example, there
// were a GType ID 0xaabbccdd that mapped to the C struct GtkWindow
// pointer type, on the Guile side, a <GtkWindow> object type
// would be created.

// The Guile foreign object types that get created primarily are just
// boxes that hold C Pointers.  The <GtkWindow> foreign object type
// has a slot "value".  Instances of the <GtkWindow> object type
// will use the "value" slot to hold a C GtkWindow pointer.

// These Guile types also have a few class-allocated slots, such as
// "ref", which points to a class-specific ref-function and "unref",
// which points to the unref-function.

/*
 * When parsing a Typelib file, an argument type is a sort of a triple
 * - type_tag: either a simple type like "unsigned", else "INTERFACE"
 *             find this with g_type_info_get_tag (typeinfo)
 * - interface_type: one of struct, enum, object, flags
 *             Find this with g_base_info_get_type (g_type_info_get_interface (typeinfo))
 * - interface_name: the actual name of type of the interface, like "Window"
 *             Find this with g_base_info_get_name (g_type_info_get_interface (typeinfo))

 * The GType wrapper is for GTypes of type
 * - STRUCT
 * - ENUM
 * - OBJECT
 * - CALLBACK
 * - FLAGS (rare)
 * - INTERFACE (rare)

 * The Guile binding only creates new GTypes when it makes GObject classes that subtype
 * existing classes.
 *
 */

// Maps GType to SCM
static SCM gtype_hash_var = SCM_UNDEFINED;
// Maps string to SCM
static SCM info_hash_var = SCM_UNDEFINED;
// Maps SCM to GType
static SCM reverse_hash_var = SCM_UNDEFINED;

// Guile's hash tables aren't safe to use in several threads at once,
// and types are defined, and looked up, in whichever thread meets them
// first.  A recursive mutex guards the tables, and the module
// definitions that go with them, while a type is being defined.
static SCM type_mutex = SCM_BOOL_F;

static void
type_lock(void)
{
    scm_dynwind_begin(0);
    scm_dynwind_lock_mutex(type_mutex);
}

static void
type_unlock(void)
{
    scm_dynwind_end();
}

static SCM
type_hash_ref(SCM table_var, SCM key, SCM dflt)
{
    type_lock();
    // hashv: a GType key may be a bignum on a 32-bit system, which
    // hashq can't find.
    SCM value = scm_hashv_ref(scm_variable_ref(table_var), key, dflt);
    type_unlock();
    return value;
}

static SCM enum_type;
static SCM flags_type;
static SCM fundamental_type;
static SCM boxed_type;
static SCM make_fundamental_proc;
static SCM type_less_p_proc;
static SCM sym_sort_key;

static SCM make_type_with_gtype(GType gtype, SCM extra_supers);
static SCM make_type_with_info(GIRegisteredTypeInfo *info, SCM slots);
static char *g_registered_type_info_get_qualified_name(GIRegisteredTypeInfo *info);
static SCM gig_type_associate(GType gtype, SCM stype);

////////////////////////////////////////////////////////////////
// Type definition
////////////////////////////////////////////////////////////////

// Given introspection info from a typelib library for a given GType,
// this makes a new Guile foreign object type and it stores the type
// in our hash table of known types.
static SCM
type_define_full(GType gtype, SCM extra_supers)
{
    assert(GSIZE_TO_POINTER(gtype) != NULL);
    SCM defs = SCM_EOL;
    SCM orig_value;
    GType parent = g_type_parent(gtype);
    GType fundamental = G_TYPE_FUNDAMENTAL(gtype);
    char *_type_class_name = gig_type_class_name_from_gtype(gtype);

    SCM hash = scm_variable_ref(gtype_hash_var);
    orig_value = scm_hashv_ref(hash, scm_from_size_t(gtype), SCM_BOOL_F);

    if (!scm_is_true(orig_value)) {
        gig_debug_load("%s - creating new %s type for %zx %s",
                       _type_class_name, g_type_name(fundamental), gtype, g_type_name(gtype));

        GType reserved = g_type_from_name(g_type_name(gtype));
        if (reserved != 0 && reserved != gtype)
            gig_critical_load("%s - %s already has %zx as registered GType", _type_class_name,
                              g_type_name(gtype), reserved);

        if (parent != G_TYPE_INVALID)
            defs = scm_append2(defs, gig_type_define(parent));

        SCM new_type = make_type_with_gtype(gtype, extra_supers);

        if (scm_is_unknown_class(new_type)) {
            g_critical("%s: could not make a class for %s", G_STRFUNC, g_type_name(gtype));
            free(_type_class_name);
            return defs;
        }

        SCM key = gig_type_associate(gtype, new_type);
        scm_define(key, new_type);
        defs = scm_cons(key, defs);

        SCM reverse_hash = scm_variable_ref(reverse_hash_var);
        gig_debug_load("Hash table sizes %d %d", SCM_HASHTABLE_N_ITEMS(hash),
                       SCM_HASHTABLE_N_ITEMS(reverse_hash));
    }
    else {
        gig_debug_load("%s - type already exists for %zx %s",
                       _type_class_name, gtype, g_type_name(gtype));
        SCM val = orig_value;

        if (SCM_UNBNDP(val))
            gig_critical("%s - %s is undefined", _type_class_name, g_type_name(gtype));
        SCM key = scm_class_name(val);
        scm_define(key, val);
        defs = scm_cons(key, defs);
    }

    free(_type_class_name);
    return defs;
}

SCM
gig_type_define_full(GType gtype, SCM extra_supers)
{
    type_lock();
    SCM defs = type_define_full(gtype, extra_supers);
    type_unlock();
    return defs;
}

SCM
gig_type_define(GType gtype)
{
    return gig_type_define_full(gtype, SCM_EOL);
}

static SCM type_define_with_info(GIRegisteredTypeInfo *info, SCM slots);

SCM
gig_type_define_with_info(GIRegisteredTypeInfo *info, SCM slots)
{
    type_lock();
    SCM defs = type_define_with_info(info, slots);
    type_unlock();
    return defs;
}

static SCM
type_define_with_info(GIRegisteredTypeInfo *info, SCM slots)
{
    SCM defs = SCM_EOL;
    if (g_registered_type_info_get_g_type(info) != G_TYPE_NONE) {
        gig_critical("gig_type_define_with_info used when GType was available, "
                     "use gig_type_define or gig_type_define_full instead.");
        return SCM_EOL;
    }

    SCM existing = gig_type_get_scheme_type_with_info(info);
    if (!scm_is_unknown_class(existing))
        return scm_cons(scm_class_name(existing), defs);

    SCM cls = make_type_with_info(info, slots);
    char *name = scm_to_utf8_symbol(scm_class_name(cls));
    char *_name = g_registered_type_info_get_qualified_name(info);
    gig_debug_load("%s - creating new type", name);
    SCM info_hash = scm_variable_ref(info_hash_var);
    scm_hashv_set_x(info_hash, scm_from_utf8_symbol(_name), cls);
    free(_name);
    free(name);
    defs = scm_cons(scm_class_name(cls), defs);
    return defs;
}

////////////////////////////////////////////////////////////////
// Type creation
////////////////////////////////////////////////////////////////

static SCM
make_type_with_gtype(GType gtype, SCM extra_supers)
{
    char *_type_class_name = gig_type_class_name_from_gtype(gtype);
    SCM type_class_name = scm_from_utf8_symbol(_type_class_name);
    free(_type_class_name);
    _type_class_name = NULL;

    GType parent = g_type_parent(gtype);
    GType fundamental = g_type_fundamental(gtype);
    SCM new_type, dsupers, slots = SCM_EOL;
    SCM hash = scm_variable_ref(gtype_hash_var);
    SCM sparent = scm_hashv_ref(hash, scm_from_size_t(parent), SCM_BOOL_F);
    // g_return_val_if_fail(scm_is_true(sparent), defs);

    switch (fundamental) {
    case G_TYPE_ENUM:
    {
        GEnumClass *_class = g_type_class_ref(gtype);
        SCM size = scm_from_uint(_class->n_values);
        SCM obarray = scm_make_hash_table(size);

        for (unsigned i = 0; i < _class->n_values; i++) {
            SCM key = scm_from_utf8_symbol(_class->values[i].value_nick);
            SCM value = scm_from_int(_class->values[i].value);
            gig_debug_load("<%s> - add enum %s %d",
                           g_type_name(gtype), _class->values[i].value_nick,
                           _class->values[i].value);
            scm_hashq_set_x(obarray, key, value);
        }
        g_type_class_unref(_class);

        dsupers = scm_list_1(sparent);
        new_type = scm_make_class_with_name(dsupers, slots, type_class_name);

        scm_set_class_obarray_slot(new_type, obarray);
        break;
    }

    case G_TYPE_FLAGS:
    {
        GFlagsClass *_class = g_type_class_ref(gtype);
        SCM size = scm_from_uint(_class->n_values);
        SCM obarray = scm_make_hash_table(size);

        for (unsigned i = 0; i < _class->n_values; i++) {
            SCM key = scm_from_utf8_symbol(_class->values[i].value_nick);
            SCM value = scm_from_uint(_class->values[i].value);
            gig_debug_load("<%s> - add flag %s %u",
                           g_type_name(gtype), _class->values[i].value_nick,
                           _class->values[i].value);
            scm_hashq_set_x(obarray, key, value);
        }
        g_type_class_unref(_class);

        dsupers = scm_list_1(sparent);
        new_type = scm_make_class_with_name(dsupers, slots, type_class_name);

        scm_set_class_obarray_slot(new_type, obarray);
        break;
    }

    case G_TYPE_BOXED:
    {
        dsupers = scm_cons(sparent, extra_supers);
        new_type = scm_make_class_with_name(dsupers, slots, type_class_name);

        GigBoxedFuncs *funcs = _boxed_funcs_for_type(gtype);

        GIRepository *repository;
        GIBaseInfo *info;
        size_t size = 0;

        repository = g_irepository_get_default();
        info = g_irepository_find_by_gtype(repository, gtype);
        if (info != NULL) {
            size = gig_type_struct_info_size(info);
            g_base_info_unref(info);
        }

        scm_set_class_ref_slot(new_type, scm_from_pointer(funcs->copy, NULL));
        scm_set_class_unref_slot(new_type, scm_from_pointer(funcs->free, NULL));
        scm_set_class_size_slot(new_type, scm_from_size_t(size));
        break;
    }

    case G_TYPE_INTERFACE:
    case G_TYPE_PARAM:
    case G_TYPE_OBJECT:
    {
        GType *interfaces = NULL;
        unsigned n_interfaces = 0;
        if (fundamental == G_TYPE_OBJECT)
            interfaces = g_type_interfaces(gtype, &n_interfaces);
        else if (fundamental == G_TYPE_INTERFACE)
            interfaces = g_type_interface_prerequisites(gtype, &n_interfaces);

        if (parent == G_TYPE_INTERFACE)
            dsupers = extra_supers;
        else
            dsupers = scm_cons(sparent, extra_supers);

        for (unsigned n = 0; n < n_interfaces; n++)
            dsupers = scm_cons(gig_type_get_scheme_type(interfaces[n]), dsupers);
        g_free(interfaces);

        // dsupers need to be sorted, or else Guile will barf
        dsupers = scm_sort_x(dsupers, type_less_p_proc);
        new_type = scm_make_class_with_name(dsupers, slots, type_class_name);
        break;

    }

    default:
    {
        GType *interfaces = NULL;
        unsigned n_interfaces = 0;
        // A fundamental instance type introduced by a library, such as
        // GtkExpression or GskRenderNode: a GTypeInstance with its own
        // reference counting, which the typelib names.
        bool new_fundamental = !scm_is_true(sparent) && G_TYPE_IS_INSTANTIATABLE(gtype);

        interfaces = g_type_interfaces(gtype, &n_interfaces);
        if (scm_is_true(sparent))
            dsupers = scm_cons(sparent, extra_supers);
        else if (new_fundamental)
            dsupers = extra_supers;     // %make-fundamental-class adds <GFundamental>
        else
            dsupers = scm_cons(fundamental_type, extra_supers);

        for (unsigned n = 0; n < n_interfaces; n++)
            dsupers = scm_cons(gig_type_get_scheme_type(interfaces[n]), dsupers);
        g_free(interfaces);

        dsupers = scm_sort_x(dsupers, type_less_p_proc);
        if (new_fundamental) {
            // Its subclasses inherit these class-allocated ref and unref
            // slots, which gig_type_transfer_object uses.
            GigTypeRefFunction ref = NULL;
            GigTypeUnrefFunction unref = NULL;
            GIBaseInfo *info = g_irepository_find_by_gtype(NULL, gtype);
            if (info != NULL) {
                if (GI_IS_OBJECT_INFO(info)) {
                    ref = g_object_info_get_ref_function_pointer(info);
                    unref = g_object_info_get_unref_function_pointer(info);
                }
                g_base_info_unref(info);
            }
            if (ref == NULL || unref == NULL)
                gig_warning_load("%s - fundamental type without ref and unref functions",
                                 g_type_name(gtype));
            new_type = scm_call_4(make_fundamental_proc, type_class_name, dsupers,
                                  scm_from_pointer(ref, NULL), scm_from_pointer(unref, NULL));
        }
        else
            new_type = scm_make_class_with_name(dsupers, slots, type_class_name);
        break;
    }
    }
    return new_type;
}

static SCM
make_type_with_info(GIRegisteredTypeInfo *info, SCM slots)
{
    SCM cls;
    char *_name = g_registered_type_info_get_qualified_name(info);
    char *name = bracketize(_name);
    SCM class_name = scm_from_utf8_symbol(name);
    GIInfoType t = g_base_info_get_type(info);

    switch (t) {
    case GI_INFO_TYPE_ENUM:
    case GI_INFO_TYPE_FLAGS:
    {
        int n_values;
        SCM obarray;
        int i;
        SCM dsupers;

        if (t == GI_INFO_TYPE_ENUM)
            dsupers = scm_list_1(gig_enum_type());
        else
            dsupers = scm_list_1(gig_flags_type());
        n_values = g_enum_info_get_n_values(info);
        cls = scm_make_class_with_name(dsupers, slots, class_name);
        obarray = scm_make_hash_table(scm_from_int(n_values));

        i = 0;
        while (i < n_values) {
            GIValueInfo *vi;
            char *_key;
            int64_t _val;
            SCM key, val;

            vi = g_enum_info_get_value(info, i);
            _key = make_scm_name(g_base_info_get_name(vi));
            key = scm_from_utf8_symbol(_key);
            _val = g_value_info_get_value(vi);

            switch (t) {
            case GI_INFO_TYPE_ENUM:
                gig_debug_load("%s - add enum %s %" PRId64, name, _key, _val);
                val = scm_from_int(_val);
                break;
            case GI_INFO_TYPE_FLAGS:
                gig_debug_load("%s - add flag %s %" PRId64, name, _key, _val);
                val = scm_from_uint(_val);
                break;
            default:
                assert_not_reached();
            }
            scm_hashq_set_x(obarray, key, val);

            g_base_info_unref(vi);
            free(_key);
            i++;
        }

        scm_set_class_obarray_slot(cls, obarray);
        break;
    }
    default:
        cls = scm_make_class_with_name(SCM_EOL, slots, class_name);
        break;
    }

    free(_name);
    free(name);
    return cls;
}

////////////////////////////////////////////////////////////////
// Helpers
////////////////////////////////////////////////////////////////

// Returns TRUE if TYPE is contained in the hash table of known types.
bool
gig_type_is_registered(GType gtype)
{
    return scm_is_true(type_hash_ref(gtype_hash_var, scm_from_size_t(gtype), SCM_BOOL_F));
}

bool
gig_type_check_typed_object(SCM obj, SCM expected_type)
{
    return SCM_IS_A_P(obj, expected_type);
}

void *
gig_type_peek_typed_object(SCM obj, SCM expected_type)
{
    g_return_val_if_fail(SCM_IS_A_P(obj, expected_type), NULL);
    return scm_to_pointer(scm_get_value_slot(obj));
}

void *
gig_type_peek_object(SCM obj)
{
    return gig_type_peek_typed_object(obj, fundamental_type);
}

// Returns OBJ's instance with a new reference, taken with its class's
// ref function, for C code that takes ownership of it.
void *
gig_type_ref_object(SCM obj)
{
    void *ptr = gig_type_peek_object(obj);
    if (ptr == NULL)
        return NULL;
    GigTypeRefFunction ref;
    ref = (GigTypeRefFunction)scm_to_pointer(scm_get_class_ref_slot(SCM_CLASS_OF(obj)));
    return ref ? ref(ptr) : ptr;
}

char *
gig_type_class_name_from_gtype(GType gtype)
{
    return bracketize(g_type_name(gtype));
}

bool
gig_type_check_object(SCM obj)
{
    return SCM_IS_A_P(obj, fundamental_type);
}

static char *
g_registered_type_info_get_qualified_name(GIRegisteredTypeInfo *info)
{
    const char *_name = g_base_info_get_attribute(info, "c:type");
    if (_name != NULL)
        return xstrdup(_name);

    const char *_namespace = g_base_info_get_namespace(info);
    const char *prefix = g_irepository_get_c_prefix(NULL, _namespace);

    // add initial % to ensure that the name is private
    return concatenate3("%", prefix, g_base_info_get_name(info));
}

char *
gig_type_class_name_from_info(GIRegisteredTypeInfo *info)
{
    char *name = g_registered_type_info_get_qualified_name(info);
    char *class_name = bracketize(name);
    free(name);
    return class_name;
}

static SCM
type_less_p(SCM a, SCM b)
{
    SCM key_a = scm_object_property(a, sym_sort_key);
    SCM key_b = scm_object_property(b, sym_sort_key);

    // reverse order
    return scm_less_p(key_b, key_a);
}

////////////////////////////////////////////////////////////////
// Type registration and lookup
////////////////////////////////////////////////////////////////

// This routine returns the integer GType ID of a scheme object, that is
// - already a GType ID encoded as size_t,
// - a foreign object for a GType
GType
scm_to_gtype(SCM x)
{
    return scm_to_gtype_full(x, NULL, SCM_ARGn);
}

GType
scm_to_gtype_full(SCM x, const char *subr, int argpos)
{
    if (scm_is_unsigned_integer(x, 0, SIZE_MAX))
        return scm_to_size_t(x);
    else if (SCM_CLASSP(x))
        return scm_to_size_t(type_hash_ref(reverse_hash_var, x, scm_from_size_t(G_TYPE_INVALID)));
    else
        scm_wrong_type_arg_msg(subr, argpos, x, "GType integer or class");
}

SCM
scm_from_gtype(GType x)
{
    // GType <-> SCM associations must go both ways
    SCM _value = type_hash_ref(gtype_hash_var, scm_from_size_t(x), SCM_BOOL_F);
    if (scm_is_true(_value) && scm_is_true(type_hash_ref(reverse_hash_var, _value, SCM_BOOL_F)))
        return _value;
    return scm_from_size_t(x);
}

// This routine returns the integer GType ID of a given
// GIR foreign object type, or an instance of a GIR foreign object type.
// It returns #f on failure.
GType
gig_type_get_gtype_from_obj(SCM x)
{
    SCM value = type_hash_ref(reverse_hash_var, x, SCM_BOOL_F);
    if (scm_is_true(value))
        return scm_to_size_t(value);
    if (SCM_INSTANCEP(x)) {
        value = type_hash_ref(reverse_hash_var, SCM_CLASS_OF(x), SCM_BOOL_F);
        if (scm_is_true(value))
            return scm_to_size_t(value);
    }

    return G_TYPE_INVALID;
}

SCM
gig_type_get_scheme_type(GType gtype)
{
    SCM _value = type_hash_ref(gtype_hash_var, scm_from_size_t(gtype), SCM_BOOL_F);

    if (scm_is_true(_value))
        return _value;
    else {
        gig_type_define(gtype);
        _value = type_hash_ref(gtype_hash_var, scm_from_size_t(gtype), SCM_BOOL_F);
        if (scm_is_false(_value))
            return scm_get_unknown_class();
        return _value;
    }
}

SCM
gig_type_get_scheme_type_with_info(GIRegisteredTypeInfo *info)
{
    char *_name = g_registered_type_info_get_qualified_name(info);
    SCM value = type_hash_ref(info_hash_var, scm_from_utf8_symbol(_name), SCM_BOOL_F);
    free(_name);
    if (scm_is_false(value))
        return scm_get_unknown_class();
    return value;
}

// The size of the struct or union INFO describes, or 0.  The typelib
// gives 0 for a few structs that aren't opaque; their sizes are known
// here.
size_t
gig_type_struct_info_size(GIBaseInfo *info)
{
    if (GI_IS_UNION_INFO(info))
        return g_union_info_get_size(info);
    if (!GI_IS_STRUCT_INFO(info))
        return 0;
    size_t size = g_struct_info_get_size(info);
    if (size == 0) {
        const char *ns = g_base_info_get_namespace(info);
        const char *name = g_base_info_get_name(info);
        // An anonymous union of its fields, 8 pointers and a
        // graphene_vec4_t, which the scanner can't size.
        if (strcmp(ns, "Gsk") == 0 && strcmp(name, "PathPoint") == 0)
            size = 8 * sizeof(void *);
    }
    return size;
}

// GObject wrappers.  Each GObject has at most one wrapper, so that
// converting the same object twice gives the same Scheme object, for
// eq?, hashq tables and object properties.  WRAPPERS maps an object's
// address to its wrapper, weakly.  The wrapper holds a toggle
// reference to the object: while anything else holds the object, the
// wrapper is protected from the collector, so that it, and what Scheme
// keeps on it, lives as long as the object; once only the wrapper holds
// the object, the wrapper may be collected, and the object is released
// as the release policy says.
static GRecMutex wrapper_lock;
static SCM wrappers = SCM_BOOL_F;
static GQuark wrapper_protected_quark;

// With WRAPPER_LOCK held: protects OBJECT's wrapper from the collector
// if anything but the wrapper holds OBJECT, and lets it be collected
// otherwise.  Toggle notifications from several threads can arrive out
// of order, so this follows OBJECT's reference count, not which
// notification came.
static void
update_wrapper_protection(GObject *object)
{
    SCM wrapper = scm_hashv_ref(wrappers, scm_from_uintptr_t((uintptr_t)object), SCM_BOOL_F);
    if (scm_is_false(wrapper))
        return;
    bool protect = g_atomic_int_get(&object->ref_count) > 1;
    bool is_protected = g_object_get_qdata(object, wrapper_protected_quark) != NULL;
    if (protect && !is_protected) {
        scm_gc_protect_object(wrapper);
        g_object_set_qdata(object, wrapper_protected_quark, GINT_TO_POINTER(1));
    }
    else if (!protect && is_protected) {
        scm_gc_unprotect_object(wrapper);
        g_object_set_qdata(object, wrapper_protected_quark, NULL);
    }
}

static void *
toggle_body(void *object)
{
    g_rec_mutex_lock(&wrapper_lock);
    update_wrapper_protection(object);
    g_rec_mutex_unlock(&wrapper_lock);
    return NULL;
}

// GLib calls this, in any thread, when the wrapper's toggle reference
// becomes the object's only reference, or stops being it.
static void
wrapper_toggle_notify(void *data, GObject *object, gboolean is_last_ref)
{
    (void)data;
    (void)is_last_ref;
    scm_with_guile(toggle_body, object);
}

// Releases the toggle reference of a wrapper that was collected.
static void
release_wrapper_ref(GObject *object)
{
    g_object_remove_toggle_ref(object, wrapper_toggle_notify, NULL);
}

static void object_unref(void *object);

static SCM
find_wrapper(GObject *object)
{
    g_rec_mutex_lock(&wrapper_lock);
    SCM wrapper = scm_hashv_ref(wrappers, scm_from_uintptr_t((uintptr_t)object), SCM_BOOL_F);
    g_rec_mutex_unlock(&wrapper_lock);
    return wrapper;
}

static void
unref_object(void *object)
{
    g_object_unref(object);
}

// The wrapper of OBJECT, of the class SCM_TYPE, that C gives with
// TRANSFER: the existing one, or a new one holding a toggle reference.
static SCM
object_wrapper(SCM scm_type, GObject *object, GITransfer transfer)
{
    // A floating reference is ours to take, as with ref_sink, which
    // doesn't add a reference.
    bool owned = (transfer != GI_TRANSFER_NOTHING);
    if (g_object_is_floating(object)) {
        g_object_ref_sink(object);
        owned = true;
    }

    SCM wrapper = find_wrapper(object);
    if (scm_is_false(wrapper)) {
        // Made without the lock held: make can run Scheme code, which
        // may raise, or wait for another thread.  The reference given
        // to us is released if it does.
        scm_dynwind_begin(0);
        if (owned)
            scm_dynwind_unwind_handler(unref_object, object, 0);
        SCM pointer = scm_from_pointer(object, NULL);
        SCM made = scm_make_with_value(scm_type, pointer);
        scm_dynwind_end();

        g_rec_mutex_lock(&wrapper_lock);
        SCM key = scm_from_uintptr_t((uintptr_t)object);
        wrapper = scm_hashv_ref(wrappers, key, SCM_BOOL_F);
        // Another thread may have made one meanwhile.
        if (scm_is_false(wrapper)) {
            wrapper = made;
            g_object_add_toggle_ref(object, wrapper_toggle_notify, NULL);
            scm_set_pointer_finalizer_x(pointer, scm_from_pointer(object_unref, NULL));
            scm_hashv_set_x(wrappers, key, wrapper);
            g_object_set_qdata(object, wrapper_protected_quark, NULL);
            update_wrapper_protection(object);
        }
        g_rec_mutex_unlock(&wrapper_lock);
    }
    // The toggle reference replaces the reference given to us.
    if (owned)
        g_object_unref(object);
    return wrapper;
}

SCM
gig_type_transfer_object(GType type, void *ptr, GITransfer transfer)
{
    if (ptr != NULL && G_TYPE_IS_CLASSED(type))
        type = G_TYPE_FROM_INSTANCE(ptr);

    gig_debug_transfer("gig_type_transfer_object(%s, %p, %d)", g_type_name(type), ptr, transfer);

    SCM scm_type = gig_type_get_scheme_type(type);
    g_return_val_if_fail(scm_is_class(scm_type), SCM_BOOL_F);
    g_return_val_if_fail(!scm_is_unknown_class(scm_type), SCM_BOOL_F);
    GigTypeRefFunction ref;
    ref = (GigTypeRefFunction)scm_to_pointer(scm_get_class_ref_slot(scm_type));
    GigTypeUnrefFunction unref;
    unref = (GigTypeUnrefFunction)scm_to_pointer(scm_get_class_unref_slot(scm_type));

    if (ptr != NULL && G_TYPE_FUNDAMENTAL(type) == G_TYPE_OBJECT)
        return object_wrapper(scm_type, ptr, transfer);

    SCM pointer;
    switch (transfer) {
    case GI_TRANSFER_NOTHING:
        if (ref)
            pointer = scm_from_pointer(ref(ptr), unref);
        else {
            // We don't own PTR and can't take a reference, so we
            // mustn't release it either.
            gig_debug_transfer("%s has no ref function", g_type_name(type));
            pointer = scm_from_pointer(ptr, NULL);
        }
        break;

    case GI_TRANSFER_CONTAINER:
    case GI_TRANSFER_EVERYTHING:
    default:
        // A floating reference handed to us is ours: sink it, or a
        // later ref_sink would sink it instead of taking a reference.
        if (ptr != NULL && G_TYPE_FUNDAMENTAL(type) == G_TYPE_PARAM) {
            // GParamSpec has no public is_floating; ref_sink doesn't
            // add a reference to a floating spec.
            GParamSpec *pspec = ptr;
            unsigned count = pspec->ref_count;
            g_param_spec_ref_sink(pspec);
            if (pspec->ref_count != count)
                g_param_spec_unref(pspec);
        }
        else if (ptr != NULL && G_TYPE_FUNDAMENTAL(type) == G_TYPE_OBJECT
                 && g_object_is_floating(ptr))
            g_object_ref_sink(ptr);
        pointer = scm_from_pointer(ptr, unref);
        break;
    }

    return scm_make_with_value(scm_type, pointer);
}

static void
gig_type_register_self(GType gtype, SCM stype)
{
    GType parent = g_type_parent(gtype);
    SCM pval;
    char *stype_str = NULL, *old_stype_str = NULL;
    SCM hash = scm_variable_ref(gtype_hash_var);
    pval = scm_hashv_ref(hash, scm_from_size_t(gtype), SCM_BOOL_F);

    if (scm_is_true(pval) && scm_is_eq(stype, pval))
        return;
    if (scm_is_true(pval) && !scm_is_unknown_class(pval) && scm_is_unknown_class(stype))
        return;
    stype_str = scm_write_to_utf8_stringn(stype, 80);
    scm_hashv_set_x(hash, scm_from_size_t(gtype), stype);
    if (!scm_is_true(pval)) {
        if (parent)
            gig_debug_load("%s - registering a new %s type for %zx as %s", g_type_name(gtype),
                           g_type_name(parent), gtype, stype_str);
        else
            gig_debug_load("%s - registering a new type for %zx as %s", g_type_name(gtype), gtype,
                           stype_str);
    }
    else {
        old_stype_str = scm_write_to_utf8_stringn(pval, 80);
        if (parent)
            gig_debug_load("%s - re-registering %s type for %zx from %s to %s", g_type_name(gtype),
                           g_type_name(parent), gtype, old_stype_str, stype_str);
        else
            gig_debug_load("%s - re-registering type for %zx from %s to %s", g_type_name(gtype),
                           gtype, old_stype_str, stype_str);
        free(old_stype_str);
    }
    free(stype_str);
}

// Given a GType integer but no introspection information, this stores
// that GType in our hash table of known types without creating an
// associated foreign object type.
void
gig_type_register(GType gtype, SCM stype)
{
    type_lock();
    GType parent = g_type_parent(gtype);
    if (parent != 0)
        gig_type_register_self(parent, scm_get_unknown_class());
    gig_type_register_self(gtype, stype);
    type_unlock();
}


static SCM
gig_type_associate(GType gtype, SCM stype)
{
    gig_type_register_self(gtype, stype);
    SCM hash = scm_variable_ref(gtype_hash_var);
    SCM reverse_hash = scm_variable_ref(reverse_hash_var);
    scm_set_object_property_x(stype, sym_sort_key, scm_from_size_t(SCM_HASHTABLE_N_ITEMS(hash)));
    scm_hashv_set_x(reverse_hash, stype, scm_from_size_t(gtype));
    return scm_class_name(stype);
}

GType
gig_type_get_c_array_type()
{
    static GType type = 0;
    if (type == 0)
        type = g_type_from_name("CArray");
    if (type == 0)
        gig_error("CArray type is used before it is initialized");

    return type;
}

SCM
gig_object_type()
{
    static SCM stype = SCM_BOOL_F;
    if (scm_is_false(stype))
        stype = gig_type_get_scheme_type(G_TYPE_OBJECT);
    return stype;
}

SCM
gig_paramspec_type()
{
    static SCM stype = SCM_BOOL_F;
    if (scm_is_false(stype))
        stype = gig_type_get_scheme_type(G_TYPE_PARAM);
    return stype;
}

SCM
gig_enum_type()
{
    return enum_type;
}

SCM
gig_flags_type()
{
    return flags_type;
}

SCM
gig_value_type()
{
    static SCM stype = SCM_BOOL_F;
    if (scm_is_false(stype))
        stype = gig_type_get_scheme_type(G_TYPE_VALUE);
    return stype;
}

SCM
gig_closure_type()
{
    static SCM stype = SCM_BOOL_F;
    if (scm_is_false(stype))
        stype = gig_type_get_scheme_type(G_TYPE_CLOSURE);
    return stype;
}

////////////////////////////////////////////////////////////////
// GUILE API

// This Guile API routine returns the integer GType ID of a given GIR
// foreign object type, or an instance of a GIR foreign object type.
// It returns #f on failure.
static SCM
scm_type_get_gtype(SCM x)
{
    GType type = gig_type_get_gtype_from_obj(x);
    if (type != G_TYPE_INVALID)
        return scm_from_size_t(type);
    else
        return SCM_BOOL_F;
}

// Wraps the C instance or boxed value S_POINTER points to, which C
// lends, as a Scheme object, the way a C argument with transfer none
// is: the object holds a reference, or a copy.  For callbacks whose
// arguments are untyped pointers, such as a GCompareDataFunc.  Without
// S_CLASS, S_POINTER must point to a type instance, such as a GObject;
// its own class is used.  With S_CLASS, it must point to an instance of
// that class, or to a value of that boxed type.  #f for NULL.
static SCM
scm_pointer_to_object(SCM s_pointer, SCM s_class)
{
    const char *subr = "pointer->object";
    SCM_ASSERT_TYPE(SCM_POINTER_P(s_pointer), s_pointer, SCM_ARG1, subr, "pointer");
    void *ptr = scm_to_pointer(s_pointer);
    if (ptr == NULL)
        return SCM_BOOL_F;

    if (SCM_UNBNDP(s_class)) {
        if (!G_TYPE_CHECK_INSTANCE(ptr)
            || !G_TYPE_IS_CLASSED(G_TYPE_FROM_INSTANCE(ptr)))
            scm_wrong_type_arg_msg(subr, SCM_ARG1, s_pointer, "pointer to a type instance");
        return gig_type_transfer_object(G_TYPE_FROM_INSTANCE(ptr), ptr, GI_TRANSFER_NOTHING);
    }

    GType type = scm_is_class(s_class) ? gig_type_get_gtype_from_obj(s_class) : G_TYPE_INVALID;
    if (type == G_TYPE_INVALID)
        scm_wrong_type_arg_msg(subr, SCM_ARG2, s_class, "class with a GType");
    if (G_TYPE_IS_INSTANTIATABLE(type) || G_TYPE_IS_INTERFACE(type)) {
        if (!G_TYPE_CHECK_INSTANCE_TYPE(ptr, type))
            scm_wrong_type_arg_msg(subr, SCM_ARG1, s_pointer, g_type_name(type));
        return gig_type_transfer_object(G_TYPE_FROM_INSTANCE(ptr), ptr, GI_TRANSFER_NOTHING);
    }
    if (G_TYPE_IS_BOXED(type))
        return gig_type_transfer_object(type, g_boxed_copy(type, ptr), GI_TRANSFER_EVERYTHING);
    scm_wrong_type_arg_msg(subr, SCM_ARG2, s_class, "class of an instance or boxed type");
}

// Given an integer that is a GType, this returns an associated Guile
// type, if one exists.
static SCM
scm_type_gtype_get_scheme_type(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-scheme-type",
                    "integer");
    GType type = scm_to_uintptr_t(s_gtype);
    return gig_type_get_scheme_type(type);
}

// Given an integer that is a GType, this returns a Guile string of
// the type's name.
static SCM
scm_type_gtype_get_name(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-name", "integer");
    GType type = scm_to_uintptr_t(s_gtype);
    if (gig_type_is_registered(type))
        return scm_from_utf8_string(g_type_name(type));

    return scm_from_utf8_string("invalid");
}

// Given a Guile integer that is a GType, this returns a Guile integer
// that is the GType of this type's parent.
static SCM
scm_type_gtype_get_parent(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-parent", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_uintptr_t(g_type_parent(type));
    return SCM_BOOL_F;
}

// Given a Guile integer that is a GType, this returns a Guile integer
// that is the GType of this type's fundamental parent.
static SCM
scm_type_gtype_get_fundamental(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-fundamental",
                    "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_uintptr_t(g_type_fundamental(type));
    return SCM_BOOL_F;
}

// Given a Guile integer that is a GType, this returns a list of Guile
// integers that are the children types of this GType
static SCM
scm_type_gtype_get_children(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-children", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    SCM ret = SCM_EOL;

    if (gig_type_is_registered(type)) {
        GType *children;
        unsigned n_children, i;
        SCM entry;

        children = g_type_children(type, &n_children);
        for (i = 0; i < n_children; i++) {
            entry = scm_from_uintptr_t(children[i]);
            ret = scm_append(scm_list_2(ret, scm_list_1(entry)));
        }
        g_free(children);
    }

    return ret;
}

// Given a Guile integer that is a GType, this returns a list of Guile
// integers that are the interface types of this GType
static SCM
scm_type_gtype_get_interfaces(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-interfaces", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    SCM ret = SCM_EOL;

    if (gig_type_is_registered(type)) {
        GType *interfaces;
        unsigned n_interfaces, i;
        SCM entry;

        interfaces = g_type_interfaces(type, &n_interfaces);
        for (i = 0; i < n_interfaces; i++) {
            entry = scm_from_uintptr_t(interfaces[i]);
            ret = scm_append(scm_list_2(ret, scm_list_1(entry)));
        }
        g_free(interfaces);
    }

    return ret;
}

// Given a Guile integer that is a GType, this returns an integer
// which is the depth of this GType in its GObject class structure
static SCM
scm_type_gtype_get_depth(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-get-depth", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_uint(g_type_depth(type));
    return SCM_BOOL_F;
}

// Given a Guile integer that is a GType, this returns #t
// if the GType is a GObject interface type.
static SCM
scm_type_gtype_is_interface_p(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-is-interface?", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_bool(G_TYPE_IS_INTERFACE(type));
    return SCM_BOOL_F;
}

// Given a Guile integer that is a GType, this returns #t if the GType
// is a GObject classed type.
static SCM
scm_type_gtype_is_classed_p(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-is-classed?", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_bool(G_TYPE_IS_CLASSED(type));
    return SCM_BOOL_F;
}

// Given a Guile integer that is a GType, this returns #t if the GType
// is a GObject type can be used to instantiate objects.
static SCM
scm_type_gtype_is_instantiatable_p(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-is-instantiatable?",
                    "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_bool(G_TYPE_IS_INSTANTIATABLE(type));
    return SCM_BOOL_F;
}

// Given a Guile integer that is a GType, this returns #t if the GType
// is a GObject type than can be base class for another type.
static SCM
scm_type_gtype_is_derivable_p(SCM s_gtype)
{
    SCM_ASSERT_TYPE(scm_is_integer(s_gtype), s_gtype, SCM_ARG1, "gtype-is-derivable?", "integer");
    GType type = scm_to_uintptr_t(s_gtype);

    if (gig_type_is_registered(type))
        return scm_from_bool(G_TYPE_IS_DERIVABLE(type));
    return SCM_BOOL_F;
}

// Given two Guile integers that are GTypes, with the first this
// returns #t if the second class is a base class to the first class
static SCM
scm_type_gtype_is_a_p(SCM gself, SCM gparent)
{
    SCM_ASSERT_TYPE(scm_is_integer(gself), gself, SCM_ARG1, "gtype-is-a?", "integer");
    SCM_ASSERT_TYPE(scm_is_integer(gparent), gparent, SCM_ARG2, "gtype-is-a?", "integer");

    GType self, parent;
    self = scm_to_uintptr_t(gself);
    parent = scm_to_uintptr_t(gparent);

    if (gig_type_is_registered(self) && gig_type_is_registered(parent))
        return scm_from_bool(g_type_is_a(self, parent));
    return SCM_BOOL_F;
}

static SCM
scm_allocate_boxed(SCM type)
{
    SCM_ASSERT_TYPE(SCM_SUBCLASSP(type, boxed_type), type, SCM_ARG1,
                    "%allocate-boxed", "boxed type");
    SCM s_size = scm_get_class_size_slot(type);

    size_t size = scm_to_size_t(s_size);

    if (size == 0)
        scm_out_of_range("%allocate-boxed", s_size);

    // The block is freed with the type's own free function, which must
    // match how it was allocated.  Since GLib 2.76, GSlice uses malloc,
    // as g_malloc does.  Before, many types are freed with
    // g_slice_free, and some with other allocators, so the type makes a
    // zeroed copy itself.  A GValue is freed with g_free, and can't be
    // copied uninitialized.  A type whose copy takes a reference, such
    // as GIOChannel, returns the zeroed block itself, which is kept.
    GType gtype = gig_type_get_gtype_from_obj(type);
    void *boxed;
    if (glib_check_version(2, 76, 0) != NULL && G_TYPE_IS_BOXED(gtype)
        && gtype != G_TYPE_VALUE) {
        void *zeroed = g_malloc0(size);
        boxed = g_boxed_copy(gtype, zeroed);
        if (boxed != zeroed)
            g_free(zeroed);
    }
    else
        boxed = g_malloc0(size);
    GigTypeUnrefFunction unref;
    unref = (GigTypeUnrefFunction)scm_to_pointer(scm_get_class_unref_slot(type));
    SCM pointer = scm_from_pointer(boxed, unref);

    return scm_make_with_value(type, pointer);
}

// How the objects of collected wrappers are released.  Typelibs don't
// say in which thread an object may be disposed of, so the application
// chooses, once, for every object: in an idle source of the default
// main context, at once in the thread that collected the wrapper, or,
// by default, when it drains them itself.
typedef enum
{
    RELEASE_EXPLICIT,
    RELEASE_MAIN_CONTEXT,
    RELEASE_GC_THREAD,
} ReleasePolicy;

// The policy, whether it was set, the objects waiting to be released,
// and whether an idle source to release them is pending, all guarded
// by PENDING_UNREF_LOCK.
static GMutex pending_unref_lock;
static ReleasePolicy release_policy = RELEASE_EXPLICIT;
static bool release_policy_set = false;
static GSList *pending_unrefs = NULL;
static bool pending_unref_scheduled = false;

static SCM sym_explicit;
static SCM sym_main_context;
static SCM sym_gc_thread;

// Releases the objects of PENDING, and frees it.  Returns how many
// there were.
static size_t
release_unrefs(GSList *pending)
{
    size_t n = 0;
    for (GSList *x = pending; x != NULL; x = x->next, n++)
        release_wrapper_ref(x->data);
    g_slist_free(pending);
    return n;
}

// With PENDING_UNREF_LOCK held: takes the waiting objects.
static GSList *
take_pending_unrefs(void)
{
    GSList *pending = pending_unrefs;
    pending_unrefs = NULL;
    return pending;
}

// Releases the waiting objects, and returns how many there were.
static size_t
release_pending_unrefs(void)
{
    g_mutex_lock(&pending_unref_lock);
    GSList *pending = take_pending_unrefs();
    g_mutex_unlock(&pending_unref_lock);
    return release_unrefs(pending);
}

// Called from Scheme: releasing an object can run Scheme code, such as
// a dispose override or a signal handler, whose error is raised once
// the objects are all released.
static size_t
release_unrefs_from_scheme(GSList *pending)
{
    SCM callerr = gig_callerr_begin();
    size_t n = release_unrefs(pending);
    gig_callerr_end(callerr);
    return n;
}

static gboolean
release_pending_unrefs_in_context(void *data)
{
    (void)data;
    g_mutex_lock(&pending_unref_lock);
    pending_unref_scheduled = false;
    g_mutex_unlock(&pending_unref_lock);
    release_pending_unrefs();
    return G_SOURCE_REMOVE;
}

// With PENDING_UNREF_LOCK held: whether an idle source must be added
// to release the waiting objects.  The caller adds it after letting go
// of the lock.
static bool
need_idle_source(void)
{
    if (release_policy != RELEASE_MAIN_CONTEXT || pending_unrefs == NULL
        || pending_unref_scheduled)
        return false;
    pending_unref_scheduled = true;
    return true;
}

static void
add_idle_source(void)
{
    g_idle_add_full(G_PRIORITY_DEFAULT, release_pending_unrefs_in_context, NULL, NULL);
}

// The unref function of GObject wrappers.  The collector calls it in
// a thread of its own, or in the thread that calls gc.  The release
// policy says whether the object is released here or waits.
static void
object_unref(void *object)
{
    g_mutex_lock(&pending_unref_lock);
    if (release_policy == RELEASE_GC_THREAD) {
        g_mutex_unlock(&pending_unref_lock);
        release_wrapper_ref(object);
        return;
    }
    pending_unrefs = g_slist_prepend(pending_unrefs, object);
    bool schedule = need_idle_source();
    g_mutex_unlock(&pending_unref_lock);
    if (schedule)
        add_idle_source();
}

static SCM
policy_to_symbol(ReleasePolicy policy)
{
    switch (policy) {
    case RELEASE_MAIN_CONTEXT:
        return sym_main_context;
    case RELEASE_GC_THREAD:
        return sym_gc_thread;
    case RELEASE_EXPLICIT:
    default:
        return sym_explicit;
    }
}

static SCM
scm_gobject_release_policy(void)
{
    g_mutex_lock(&pending_unref_lock);
    ReleasePolicy policy = release_policy;
    g_mutex_unlock(&pending_unref_lock);
    return policy_to_symbol(policy);
}

static SCM
scm_set_gobject_release_policy_x(SCM s_policy)
{
#define FUNC_NAME "set-gobject-release-policy!"
    // Any attempt after the first fails, even with a policy that
    // isn't one.
    g_mutex_lock(&pending_unref_lock);
    if (release_policy_set) {
        SCM current = policy_to_symbol(release_policy);
        g_mutex_unlock(&pending_unref_lock);
        scm_misc_error(FUNC_NAME, "the GObject release policy is already set, to ~S",
                       scm_list_1(current));
    }
    g_mutex_unlock(&pending_unref_lock);

    ReleasePolicy policy;
    if (scm_is_eq(s_policy, sym_explicit))
        policy = RELEASE_EXPLICIT;
    else if (scm_is_eq(s_policy, sym_main_context))
        policy = RELEASE_MAIN_CONTEXT;
    else if (scm_is_eq(s_policy, sym_gc_thread))
        policy = RELEASE_GC_THREAD;
    else
        scm_wrong_type_arg_msg(FUNC_NAME, 1, s_policy,
                               "explicit, main-context or gc-thread");

    g_mutex_lock(&pending_unref_lock);
    // Another thread may have set it meanwhile.
    if (release_policy_set) {
        SCM current = policy_to_symbol(release_policy);
        g_mutex_unlock(&pending_unref_lock);
        scm_misc_error(FUNC_NAME, "the GObject release policy is already set, to ~S",
                       scm_list_1(current));
    }
    release_policy_set = true;
    release_policy = policy;
    // The objects already waiting follow the new policy too.  With
    // gc-thread, they are taken with the lock held, so that they are
    // released in this thread, not by a drain in another.
    bool schedule = need_idle_source();
    GSList *release_now = (policy == RELEASE_GC_THREAD) ? take_pending_unrefs() : NULL;
    g_mutex_unlock(&pending_unref_lock);
    if (schedule)
        add_idle_source();
    release_unrefs_from_scheme(release_now);
    return SCM_UNSPECIFIED;
#undef FUNC_NAME
}

static SCM
scm_drain_gobject_releases(void)
{
    g_mutex_lock(&pending_unref_lock);
    GSList *pending = take_pending_unrefs();
    g_mutex_unlock(&pending_unref_lock);
    return scm_from_size_t(release_unrefs_from_scheme(pending));
}

static SCM
scm_pending_gobject_release_count(void)
{
    g_mutex_lock(&pending_unref_lock);
    size_t n = g_slist_length(pending_unrefs);
    g_mutex_unlock(&pending_unref_lock);
    return scm_from_size_t(n);
}

static void type_define_fundamental(GType type, SCM extra_supers,
                                    GigTypeRefFunction ref, GigTypeUnrefFunction unref);

void
gig_type_define_fundamental(GType type, SCM extra_supers,
                            GigTypeRefFunction ref, GigTypeUnrefFunction unref)
{
    type_lock();
    type_define_fundamental(type, extra_supers, ref, unref);
    type_unlock();
}

static void
type_define_fundamental(GType type, SCM extra_supers,
                        GigTypeRefFunction ref, GigTypeUnrefFunction unref)
{
    GIBaseInfo *info;

    if (gig_type_is_registered(type)) {
        gig_warning("not redefining fundamental type %s", g_type_name(type));
        return;
    }

    assert(scm_is_true(scm_module_public_interface(scm_current_module())));

    info = g_irepository_find_by_gtype(NULL, type);
    if (info != NULL) {
        if (g_base_info_get_type(info) == GI_INFO_TYPE_OBJECT) {
            GIObjectInfoRefFunction _ref;
            GIObjectInfoUnrefFunction _unref;
            _ref = g_object_info_get_ref_function_pointer(info);
            _unref = g_object_info_get_unref_function_pointer(info);
            if (_ref)
                ref = _ref;
            if (_unref)
                unref = _unref;
        }
        g_base_info_unref(info);
    }

    scm_dynwind_begin(0);
    char *class_name = scm_dynfree(gig_type_class_name_from_gtype(type));

    SCM new_type = scm_call_4(make_fundamental_proc,
                              scm_from_utf8_symbol(class_name),
                              extra_supers,
                              scm_from_pointer(ref, NULL),
                              scm_from_pointer(unref, NULL));

    SCM key = gig_type_associate(type, new_type);
    scm_define(key, new_type);
    scm_module_export(scm_current_module(), scm_list_1(key));
    scm_dynwind_end();
}

static SCM
scm_g_type_register_static_simple_unsafe(SCM parent_type, SCM name, SCM flags)
{
    GType ret;
    char *str = scm_to_utf8_string(name);
    ret = g_type_register_static_simple(scm_to_size_t(parent_type), str,
                                        0, NULL, 0, NULL,
                                        scm_to_int(flags));
    free(str);
    return scm_from_size_t(ret);
}

static SCM
scm_g_type_name_unsafe(SCM gtype)
{
    return scm_from_utf8_string(g_type_name(scm_to_size_t(gtype)));
}

static SCM
scm_g_type_parent_unsafe(SCM gtype)
{
    return scm_from_size_t(g_type_parent(scm_to_size_t(gtype)));
}

static SCM
scm_gig_type_define_full_unsafe(SCM gtype, SCM supers)
{
    return gig_type_define_full(scm_to_size_t(gtype), supers);
}

static SCM
scm_make_type_with_gtype_unsafe(SCM gtype, SCM extra_supers)
{
    return make_type_with_gtype(scm_to_size_t(gtype), extra_supers);
}

static void
gig_init_types_once(void)
{
    type_mutex = scm_permanent_object(scm_make_recursive_mutex());
    wrappers = scm_permanent_object(scm_make_weak_value_hash_table(SCM_UNDEFINED));
    wrapper_protected_quark = g_quark_from_static_string("guile-gi-wrapper-protected");
    init_core_oop();

    scm_c_define("G_TYPE_ARRAY", scm_from_size_t(G_TYPE_ARRAY));
    scm_c_define("G_TYPE_BOOLEAN", scm_from_size_t(G_TYPE_BOOLEAN));
    scm_c_define("G_TYPE_BOXED", scm_from_size_t(G_TYPE_BOXED));
    scm_c_define("G_TYPE_BYTE_ARRAY", scm_from_size_t(G_TYPE_BYTE_ARRAY));
    scm_c_define("G_TYPE_CHAR", scm_from_size_t(G_TYPE_CHAR));
    scm_c_define("G_TYPE_CLOSURE", scm_from_size_t(G_TYPE_CLOSURE));
    scm_c_define("G_TYPE_DOUBLE", scm_from_size_t(G_TYPE_DOUBLE));
    scm_c_define("G_TYPE_ENUM", scm_from_size_t(G_TYPE_ENUM));
    scm_c_define("G_TYPE_FLAGS", scm_from_size_t(G_TYPE_FLAGS));
    scm_c_define("G_TYPE_FLOAT", scm_from_size_t(G_TYPE_FLOAT));
    scm_c_define("G_TYPE_GTYPE", scm_from_size_t(G_TYPE_GTYPE));
    scm_c_define("G_TYPE_HASH_TABLE", scm_from_size_t(G_TYPE_HASH_TABLE));
    scm_c_define("G_TYPE_INT", scm_from_size_t(G_TYPE_INT));
    scm_c_define("G_TYPE_INT64", scm_from_size_t(G_TYPE_INT64));
    scm_c_define("G_TYPE_INTERFACE", scm_from_size_t(G_TYPE_INTERFACE));
    scm_c_define("G_TYPE_LONG", scm_from_size_t(G_TYPE_LONG));
    scm_c_define("G_TYPE_NONE", scm_from_size_t(G_TYPE_NONE));
    scm_c_define("G_TYPE_OBJECT", scm_from_size_t(G_TYPE_OBJECT));
    scm_c_define("G_TYPE_PARAM", scm_from_size_t(G_TYPE_PARAM));
    scm_c_define("G_TYPE_POINTER", scm_from_size_t(G_TYPE_POINTER));
    scm_c_define("G_TYPE_PTR_ARRAY", scm_from_size_t(G_TYPE_PTR_ARRAY));
    scm_c_define("G_TYPE_STRING", scm_from_size_t(G_TYPE_STRING));
    scm_c_define("G_TYPE_UCHAR", scm_from_size_t(G_TYPE_UCHAR));
    scm_c_define("G_TYPE_UINT", scm_from_size_t(G_TYPE_UINT));
    scm_c_define("G_TYPE_UINT64", scm_from_size_t(G_TYPE_UINT64));
    scm_c_define("G_TYPE_ULONG", scm_from_size_t(G_TYPE_ULONG));
    scm_c_define("G_TYPE_VALUE", scm_from_size_t(G_TYPE_VALUE));
    scm_c_define("G_TYPE_VARIANT", scm_from_size_t(G_TYPE_VARIANT));

    scm_c_define("GI_TYPE_BASE_INFO", scm_from_size_t(g_base_info_gtype_get_type()));
    scm_c_define("G_TYPE_FLAG_ABSTRACT", scm_from_int(G_TYPE_FLAG_ABSTRACT));
    scm_c_define("SIZEOF_GVALUE", scm_from_size_t(sizeof(GValue)));

    scm_c_define("$object-ref-sink-ptr", scm_from_pointer(g_object_ref_sink, NULL));
    scm_c_define("$object-unref-ptr", scm_from_pointer(object_unref, NULL));
    scm_c_define("$param-spec-ref-sink-ptr", scm_from_pointer(g_param_spec_ref_sink, NULL));
    scm_c_define("$param-spec-unref-ptr", scm_from_pointer(g_param_spec_unref, NULL));
    scm_c_define("$variant-ref-sink-ptr", scm_from_pointer(g_variant_ref_sink, NULL));
    scm_c_define("$variant-unref-ptr", scm_from_pointer(g_variant_unref, NULL));
    scm_c_define("$null-ptr", scm_from_pointer(NULL, NULL));


    fundamental_type = scm_c_private_ref("gi oop", "<GFundamental>");
    boxed_type = scm_c_private_ref("gi oop", "<GBoxed>");
    enum_type = scm_c_private_ref("gi oop", "<GEnum>");
    flags_type = scm_c_private_ref("gi oop", "<GFlags>");
    make_fundamental_proc = scm_c_private_ref("gi oop", "%make-fundamental-class");

    sym_sort_key = scm_from_utf8_symbol("sort-key");
    sym_explicit = scm_from_utf8_symbol("explicit");
    sym_main_context = scm_from_utf8_symbol("main-context");
    sym_gc_thread = scm_from_utf8_symbol("gc-thread");

    gtype_hash_var = scm_c_private_lookup("gi oop", "%gtype-hash");
    reverse_hash_var = scm_c_private_lookup("gi oop", "%reverse-hash");
    info_hash_var = scm_c_private_lookup("gi oop", "%info-hash");

    type_less_p_proc = scm_c_make_gsubr("type-<?", 2, 0, 0, type_less_p);

    scm_c_define_gsubr("$type-register-static-simple", 3, 0, 0,
                       scm_g_type_register_static_simple_unsafe);
    scm_c_define_gsubr("$type-name", 1, 0, 0,
                       scm_g_type_name_unsafe);
    scm_c_define_gsubr("$type-parent", 1, 0, 0,
                       scm_g_type_parent_unsafe);

    scm_c_define_gsubr("$type-define-full", 2, 0, 0, scm_gig_type_define_full_unsafe);
    scm_c_define_gsubr("$make-type-with-gtype", 2, 0, 0, scm_make_type_with_gtype_unsafe);

    scm_c_define_gsubr("get-gtype", 1, 0, 0, scm_type_get_gtype);
    scm_c_define_gsubr("pointer->object", 1, 1, 0, scm_pointer_to_object);
    scm_c_define_gsubr("gtype-get-scheme-type", 1, 0, 0, scm_type_gtype_get_scheme_type);
    scm_c_define_gsubr("gtype-get-name", 1, 0, 0, scm_type_gtype_get_name);
    scm_c_define_gsubr("gtype-get-parent", 1, 0, 0, scm_type_gtype_get_parent);
    scm_c_define_gsubr("gtype-get-fundamental", 1, 0, 0, scm_type_gtype_get_fundamental);
    scm_c_define_gsubr("gtype-get-children", 1, 0, 0, scm_type_gtype_get_children);
    scm_c_define_gsubr("gtype-get-interfaces", 1, 0, 0, scm_type_gtype_get_interfaces);
    scm_c_define_gsubr("gtype-get-depth", 1, 0, 0, scm_type_gtype_get_depth);
    scm_c_define_gsubr("gtype-is-interface?", 1, 0, 0, scm_type_gtype_is_interface_p);
    scm_c_define_gsubr("gtype-is-classed?", 1, 0, 0, scm_type_gtype_is_classed_p);
    scm_c_define_gsubr("gtype-is-instantiatable?", 1, 0, 0, scm_type_gtype_is_instantiatable_p);
    scm_c_define_gsubr("gtype-is-derivable?", 1, 0, 0, scm_type_gtype_is_derivable_p);
    scm_c_define_gsubr("gtype-is-a?", 2, 0, 0, scm_type_gtype_is_a_p);
    scm_c_define_gsubr("%allocate-boxed", 1, 0, 0, scm_allocate_boxed);
    scm_c_define_gsubr("gobject-release-policy", 0, 0, 0, scm_gobject_release_policy);
    scm_c_define_gsubr("set-gobject-release-policy!", 1, 0, 0,
                       scm_set_gobject_release_policy_x);
    scm_c_define_gsubr("drain-gobject-releases", 0, 0, 0, scm_drain_gobject_releases);
    scm_c_define_gsubr("pending-gobject-release-count", 0, 0, 0,
                       scm_pending_gobject_release_count);
}

void
gig_init_types()
{
    static size_t type_init;
    if (g_once_init_enter(&type_init)) {
        gig_init_types_once();
        g_once_init_leave(&type_init, 1);
    }
}
