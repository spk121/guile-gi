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

#include <math.h>
#include <assert.h>
#include <string.h>
#include <stdbool.h>
#include <stdint.h>
#include <girepository.h>
#include <libguile.h>
#include "../core.h"
#include "../type.h"
#include "gig_argument.h"
#include "gig_callback_priv.h"

#define TRACE_C2S() gig_debug_transfer("[C2S] On line %d while handing %s of %s.", __LINE__, gig_type_meta_describe(meta), subr)
#define TRACE_S2C() gig_debug_transfer("[S2C] On line %d while handing %s of %s.", __LINE__, gig_type_meta_describe(meta), subr)

#define SURPRISING                                                      \
    do {                                                                \
        gig_warning("Unusual argument type '%s' %s:%d", gig_type_meta_describe(meta), __FILE__, __LINE__); \
    } while(false)

// An argument guile-gi has no conversion for: an error, which a
// program can catch, rather than the end of the process.
#define UNHANDLED                                                       \
    do {                                                                \
        scm_misc_error(subr, "guile-gi can't convert ~A",              \
                       scm_list_1(scm_from_utf8_string(gig_type_meta_describe(meta)))); \
    } while(false)

static void *later_free(slist_t **must_free, GigTypeMeta *meta, void *ptr);

// Fundamental types
static void scm_to_c_interface(S2C_ARG_DECL);
static void scm_to_c_char(S2C_ARG_DECL);
static void scm_to_c_native_instance_array(S2C_ARG_DECL);
static void scm_to_c_boolean(S2C_ARG_DECL);
static void scm_to_c_integer(S2C_ARG_DECL);
static void scm_to_c_enum(S2C_ARG_DECL);
static void scm_to_c_real(S2C_ARG_DECL);
static void scm_to_c_string(S2C_ARG_DECL);
static void scm_to_c_pointer(S2C_ARG_DECL);
static void scm_to_c_boxed(S2C_ARG_DECL);
// static void scm_to_c_param(S2C_ARG_DECL);
static void scm_to_c_object(S2C_ARG_DECL);
static void scm_to_c_variant(S2C_ARG_DECL);
static void scm_to_c_fundamental_instance(S2C_ARG_DECL);
static void scm_to_c_foreign_struct(S2C_ARG_DECL);
static void scm_to_c_native_foreign_struct_array(S2C_ARG_DECL);

// Derived types
static void scm_to_c_native_array(S2C_ARG_DECL);
static void scm_to_c_native_unichar_array(S2C_ARG_DECL);
static void scm_to_c_native_boolean_array(S2C_ARG_DECL);
static void scm_to_c_native_immediate_array(S2C_ARG_DECL);
static void scm_to_c_native_string_array(S2C_ARG_DECL);
static void scm_to_c_native_interface_array(S2C_ARG_DECL);
static void scm_to_c_native_gtype_array(S2C_ARG_DECL);
static void scm_to_c_native_array_array(S2C_ARG_DECL);
static void scm_to_c_garray(S2C_ARG_DECL);
static void scm_to_c_byte_array(S2C_ARG_DECL);
static void scm_to_c_ptr_array(S2C_ARG_DECL);
static void scm_to_c_ghashtable(S2C_ARG_DECL);
static void scm_to_c_list(S2C_ARG_DECL);

// Fundamental types
static void c_interface_to_scm(C2S_ARG_DECL);
static void c_char_to_scm(C2S_ARG_DECL);
static void c_boolean_to_scm(C2S_ARG_DECL);
static void c_integer_to_scm(C2S_ARG_DECL);
static void c_enum_to_scm(C2S_ARG_DECL);
static void c_real_to_scm(C2S_ARG_DECL);
static void c_string_to_scm(C2S_ARG_DECL);
static void c_pointer_to_scm(C2S_ARG_DECL);
static void c_boxed_to_scm(C2S_ARG_DECL);
static void c_param_to_scm(C2S_ARG_DECL);
static void c_object_to_scm(C2S_ARG_DECL);
static void c_variant_to_scm(C2S_ARG_DECL);
static void c_fundamental_instance_to_scm(C2S_ARG_DECL);
static void c_foreign_struct_to_scm(C2S_ARG_DECL);
static void c_native_foreign_struct_array_to_scm(C2S_ARG_DECL, size_t length);

// Derived types
static void c_byte_array_to_scm(C2S_ARG_DECL);
static void c_native_array_to_scm(C2S_ARG_DECL);
static void c_garray_to_scm(C2S_ARG_DECL);
static void c_gptrarray_to_scm(C2S_ARG_DECL);
static void c_ghashtable_to_scm(C2S_ARG_DECL);
static void c_list_to_scm(C2S_ARG_DECL);

// Use this to register allocated data to be freed after use.
static void *
later_free(slist_t **must_free, GigTypeMeta *meta, void *ptr)
{
    if ((must_free != NULL) && meta->transfer != GI_TRANSFER_EVERYTHING)
        slist_prepend(must_free, ptr);
    return ptr;
}

#define LATER_FREE(_ptr) later_free(must_free, meta, _ptr)

// For an array we allocated to pass to C.  With transfer container
// the callee takes the array (but not its elements), so it is ours to
// free only with transfer none.
static void *
later_free_container(slist_t **must_free, GigTypeMeta *meta, void *ptr)
{
    if ((must_free != NULL) && meta->transfer == GI_TRANSFER_NOTHING)
        slist_prepend(must_free, ptr);
    return ptr;
}

#define LATER_FREE_CONTAINER(_ptr) later_free_container(must_free, meta, _ptr)

// A GArray, GPtrArray or GByteArray argument with transfer none is
// ours to free when the call is done, like a hash table.
static void
later_unref(slist_t **must_free, GigTypeMeta *meta, void (*unref)(void *), void *array)
{
    if (meta->transfer == GI_TRANSFER_NOTHING && must_free != NULL)
        scm_dynwind_unwind_handler(unref, array, SCM_F_WIND_EXPLICITLY);
}

static GType
child_type(GigTypeMeta *meta, GIArgument *arg)
{
    if ((arg != NULL) && (arg->v_pointer != NULL) && G_IS_OBJECT(arg->v_pointer)
        && g_type_is_a(G_OBJECT_TYPE(arg->v_pointer), meta->gtype)) {
        return G_OBJECT_TYPE(arg->v_pointer);
    }
    return meta->gtype;
}

// This returns the number of elements (not necessarily bytes) in ARG.
static size_t
zero_terminated_array_length(GigTypeMeta *meta, GIArgument *arg)
{
    assert(meta != NULL);
    assert(arg != NULL);

    if (arg->v_pointer == NULL)
        return 0;
    else if (G_TYPE_FUNDAMENTAL(meta->params[0].gtype) == G_TYPE_STRING
             || meta->params[0].gtype == G_TYPE_PRIV_C_ARRAY)
        // an array of pointers, to strings or to arrays
        return strvlen((const char **)arg->v_pointer);
    else {
        size_t item_size = gig_meta_real_item_size(&meta->params[0]);
        GType fundamental = G_TYPE_FUNDAMENTAL(meta->params[0].gtype);
        if (fundamental == G_TYPE_ENUM || fundamental == G_TYPE_FLAGS)
            item_size = sizeof(int);

        assert(item_size > 0);

        switch (item_size) {
        case 0:
            assert_not_reached();
        case 1:
            return strlen(arg->v_string);
        case 2:
        {
            int16_t *ptr = arg->v_pointer;
            size_t length = 0;
            while (*ptr++ != 0)
                length++;
            return length;
        }
        case 4:
        {
            int32_t *ptr = arg->v_pointer;
            size_t length = 0;
            while (*ptr++ != 0)
                length++;
            return length;
        }
        case 8:
        {
            int64_t *ptr = arg->v_pointer;
            size_t length = 0;
            while (*ptr++ != 0)
                length++;
            return length;
        }
        default:
        {
            char *ptr = arg->v_pointer;
            bool non_null;
            size_t length = 0;
            while(1) {
                non_null = false;
                for (size_t i = 0; i < item_size; i++) {
                    if (ptr[i] != 0) {
                        non_null = true;
                    }
		}
		if (non_null) {
		    length ++;
		    ptr += item_size;
		}
		else
		    break;
	    };

            return length;
        }
	}
    }
    gig_return_val_if_reached(GIG_ARRAY_SIZE_UNKNOWN);
}

//////////////////////////////////////////////////////////
// CONVERTING SCM OBJECTS TO GIARGUMENTS
//////////////////////////////////////////////////////////

// This is the main entry point of the conversion of SCM objects to
// GIArguments.
void
gig_argument_scm_to_c(S2C_ARG_DECL)
{
    TRACE_S2C();
    arg->v_pointer = NULL;
    if (size)
        *size = 0;

    // Plain structs without a GType, such as GskRoundedRect.  Their
    // pseudo-GType is a pointer type, so check before the switch.
    if (meta->gtype == G_TYPE_PRIV_FOREIGN_STRUCT) {
        scm_to_c_foreign_struct(S2C_ARGS);
        return;
    }

    GType fundamental_type = G_TYPE_FUNDAMENTAL(meta->gtype);
    switch (fundamental_type) {
    case G_TYPE_INVALID:
        UNHANDLED;
        break;
    case G_TYPE_NONE:
        SURPRISING;
        arg->v_pointer = NULL;
        break;
    case G_TYPE_INTERFACE:
        scm_to_c_interface(S2C_ARGS);
        break;
    case G_TYPE_CHAR:
    case G_TYPE_UCHAR:
        scm_to_c_char(S2C_ARGS);
        break;
    case G_TYPE_BOOLEAN:
        scm_to_c_boolean(S2C_ARGS);
        break;
    case G_TYPE_INT:
    case G_TYPE_UINT:
    case G_TYPE_LONG:
    case G_TYPE_ULONG:
    case G_TYPE_INT64:
    case G_TYPE_UINT64:
        scm_to_c_integer(S2C_ARGS);
        break;
    case G_TYPE_ENUM:
    case G_TYPE_FLAGS:
        scm_to_c_enum(S2C_ARGS);
        break;
    case G_TYPE_FLOAT:
    case G_TYPE_DOUBLE:
        scm_to_c_real(S2C_ARGS);
        break;
    case G_TYPE_STRING:
        scm_to_c_string(S2C_ARGS);
        break;
    case G_TYPE_POINTER:
        scm_to_c_pointer(S2C_ARGS);
        break;
    case G_TYPE_BOXED:
        scm_to_c_boxed(S2C_ARGS);
        break;
    case G_TYPE_PARAM:
        // Reference counted like the fundamental instance types.
        scm_to_c_fundamental_instance(S2C_ARGS);
        break;
    case G_TYPE_OBJECT:
        scm_to_c_object(S2C_ARGS);
        break;
    case G_TYPE_VARIANT:
        scm_to_c_variant(S2C_ARGS);
        break;
    default:
        // Fundamental instance types from libraries, e.g. GtkExpression.
        if (G_TYPE_IS_INSTANTIATABLE(fundamental_type))
            scm_to_c_fundamental_instance(S2C_ARGS);
        else
            UNHANDLED;
        break;
    }
}

static void
scm_to_c_interface(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (meta->is_nullable && scm_is_false(object))
        arg->v_pointer = NULL;
    else {
        if (!gig_type_check_typed_object(object, gig_type_get_scheme_type(meta->gtype)))
            scm_wrong_type_arg_msg(subr, argpos, object, g_type_name(meta->gtype));
        arg->v_pointer = gig_type_peek_object(object);
        // The receiver takes a reference; the Scheme object keeps its own.
        if (meta->transfer == GI_TRANSFER_EVERYTHING && G_IS_OBJECT(arg->v_pointer))
            g_object_ref(arg->v_pointer);
    }
}

static void
scm_to_c_char(S2C_ARG_DECL)
{
    TRACE_S2C();
    GType t = meta->gtype;

    if (!scm_is_integer(object) && !scm_is_char(object))
        scm_wrong_type_arg_msg(subr, argpos, object, "int8");

    if (t == G_TYPE_CHAR) {
        if (scm_is_char(object)) {
            if (SCM_CHAR(object) > 255)
                scm_out_of_range(subr, object);
            else
                arg->v_int8 = (uint8_t)SCM_CHAR(object);
        }
        else if (!scm_is_signed_integer(object, INT8_MIN, INT8_MAX))
            scm_out_of_range(subr, object);
        else
            arg->v_int8 = scm_to_int8(object);
    }
    else if (t == G_TYPE_UCHAR) {
        if (scm_is_char(object)) {
            if (SCM_CHAR(object) > 255)
                scm_out_of_range(subr, object);
            else
                arg->v_uint8 = (uint8_t)SCM_CHAR(object);
        }
        else if (!scm_is_unsigned_integer(object, 0, UINT8_MAX))
            scm_out_of_range(subr, object);
        else
            arg->v_uint8 = scm_to_uint8(object);
    }
}

static void
scm_to_c_boolean(S2C_ARG_DECL)
{
    TRACE_S2C();

    // As in Scheme, every value but #f is true, so a callback whose
    // result is a boolean may return anything.  A callback that gives
    // no answer, returning the unspecified value, says FALSE: say,
    // that it didn't handle an event, or that its source is done.
    arg->v_boolean = scm_is_true(object) && !scm_is_eq(object, SCM_UNSPECIFIED);
}

static void
scm_to_c_integer(S2C_ARG_DECL)
{
    TRACE_S2C();
    GType t = meta->gtype;
    if (t == G_TYPE_INT) {
#define T(t,min,max)                                                    \
        do {                                                            \
            if (!scm_is_signed_integer(object, min, max))               \
                scm_wrong_type_arg_msg(subr, argpos, object, #t);       \
            arg->v_ ## t = scm_to_ ## t(object);                        \
        } while (0)                                                     \

        switch (meta->item_size) {
        case 1:
            T(int8, INT8_MIN, INT8_MAX);
            break;
        case 2:
            T(int16, INT16_MIN, INT16_MAX);
            break;
        case 4:
            T(int32, INT32_MIN, INT32_MAX);
            break;
        case 8:
            // future-proofing for int == int64
            T(int64, INT64_MIN, INT64_MAX);
            break;
        }
#undef T
    }

    else if (t == G_TYPE_UINT) {
#define T(t,min,max)                                                    \
        do {                                                            \
            if (!scm_is_unsigned_integer(object, min, max))             \
                scm_wrong_type_arg_msg(subr, argpos, object, #t);       \
            arg->v_ ## t = scm_to_ ## t(object);                        \
        } while (0)                                                     \

        if (meta->is_unichar) {
            if (scm_is_char(object))
                arg->v_uint32 = SCM_CHAR(object);
            else if (scm_is_unsigned_integer(object, 0, SCM_CODEPOINT_MAX))
                arg->v_uint32 = scm_to_uint32(object);
            else
                scm_wrong_type_arg_msg(subr, argpos, object, "char");
        }
        else
            switch (meta->item_size) {
            case 1:
                T(uint8, 0, UINT8_MAX);
                break;
            case 2:
                T(uint16, 0, UINT16_MAX);
                break;
            case 4:
                T(uint32, 0, UINT32_MAX);
                break;
            case 8:
                // future-proofing for uint == uint64
                T(uint64, 0, UINT64_MAX);
                break;
            }
#undef T
    }

    else if (t == G_TYPE_INT64) {
        if (!scm_is_signed_integer(object, INT64_MIN, INT64_MAX))
            scm_wrong_type_arg_msg(subr, argpos, object, "int64");
        arg->v_int64 = scm_to_int64(object);
    }
    else if (t == G_TYPE_UINT64) {
        if (!scm_is_unsigned_integer(object, 0, UINT64_MAX))
            scm_wrong_type_arg_msg(subr, argpos, object, "uint64");
        arg->v_uint64 = scm_to_uint64(object);
    }
    else
        UNHANDLED;
}

// An enum argument may be given as one of its enum's values, or as its
// symbol; a flags argument as a flags value, a symbol or a list of
// symbols.  The method's specializer doesn't check them.
// The class of META's enum or flags type.  One without a GType has its
// typelib entry.  Its class is defined when it is loaded: it may not
// have been, if only a function that takes it was.
static SCM
enum_class(GigTypeMeta *meta)
{
    if (meta->gtype == G_TYPE_ENUM || meta->gtype == G_TYPE_FLAGS) {
        SCM type = gig_type_get_scheme_type_with_info(meta->enum_info);
        if (scm_is_unknown_class(type)) {
            gig_type_define_with_info(meta->enum_info, SCM_EOL);
            type = gig_type_get_scheme_type_with_info(meta->enum_info);
        }
        return type;
    }
    return gig_type_get_scheme_type(meta->gtype);
}

// The value of an enum of class TYPE given as one of its symbols, a
// number or an enum, as an argument or an element of an array.
static int
scm_to_enum_value(const char *subr, int argpos, SCM type, SCM object)
{
    if (scm_is_symbol(object))
        object = gig_symbol_to_enum(type, object);
    else if (scm_is_exact_integer(object))
        object = gig_number_to_enum(type, object);
    else if (!SCM_IS_A_P(object, type))
        scm_wrong_type_arg_msg(subr, argpos, object, "enum value, symbol or number");
    return gig_enum_to_int(object);
}

// The value of flags of class TYPE given as a symbol, a list of
// symbols, a number or flags.
static unsigned
scm_to_flags_value(const char *subr, int argpos, SCM type, SCM object)
{
    if (scm_is_symbol(object))
        object = scm_list_1(object);
    if (scm_is_list(object))
        object = gig_list_to_flags(type, object);
    else if (scm_is_exact_integer(object))
        object = gig_number_to_flags(type, object);
    else if (!SCM_IS_A_P(object, type))
        scm_wrong_type_arg_msg(subr, argpos, object,
                               "flags value, symbol, list of symbols or number");
    return gig_flags_to_uint(object);
}

static void
scm_to_c_enum(S2C_ARG_DECL)
{
    TRACE_S2C();
    GType fundamental_type = G_TYPE_FUNDAMENTAL(meta->gtype);
    SCM type = enum_class(meta);
    if (fundamental_type == G_TYPE_ENUM)
        arg->v_int = scm_to_enum_value(subr, argpos, type, object);
    else if (fundamental_type == G_TYPE_FLAGS)
        arg->v_uint = scm_to_flags_value(subr, argpos, type, object);
    else
        UNHANDLED;
}

static void
scm_to_c_real(S2C_ARG_DECL)
{
    TRACE_S2C();
    GType t = meta->gtype;

    if (t == G_TYPE_FLOAT) {
        if (!scm_is_real(object))
            scm_wrong_type_arg_msg(subr, argpos, object, "float32");
        gdouble dtmp = scm_to_double(object);
        // Infinities and NaN are floats; finite values beyond them
        // aren't, nor is an exact number too large for a double.
        if (isfinite(dtmp) ? (dtmp > FLT_MAX || dtmp < -FLT_MAX) : scm_is_exact(object))
            scm_out_of_range(subr, object);
        arg->v_float = (float)dtmp;
    }
    else if (t == G_TYPE_DOUBLE) {
        if (!scm_is_real(object))
            scm_wrong_type_arg_msg(subr, argpos, object, "float64");
        arg->v_double = scm_to_double(object);
        // An exact number too large for a double.
        if (!isfinite(arg->v_double) && scm_is_exact(object))
            scm_out_of_range(subr, object);
    }
    else
        UNHANDLED;
}

static void
scm_to_c_string(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (meta->is_nullable && scm_is_false(object)) {
        arg->v_pointer = NULL;
        return;
    }

    // Here we convert an input string into an argument.  The input
    // string is either UTF8 or locale encoded.
    if (scm_is_bytevector(object)) {
        // Some methods expect passed-in strings to be overwriteable,
        // like g_date_strftime(char *s, ...) expects 's' to be a
        // place to store an output.  Since Glib strings and Guile
        // strings have no encoding in common, we can use
        // bytevectors...

        // FIXME: is there any guarantee, that the bytevector
        // has the correct locale? This seems like a very ugly hack.
        if (meta->transfer != GI_TRANSFER_EVERYTHING) {
            // But when we're using bytevectors as a possibly writable
            // location, they do need to be null terminated.
            bool terminated = false;
            for (size_t i = 0; i < SCM_BYTEVECTOR_LENGTH(object); i++)
                if (SCM_BYTEVECTOR_CONTENTS(object)[i] == 0)
                    terminated = true;
            if (!terminated)
                scm_wrong_type_arg_msg(subr, argpos, object, "null-terminated bytevector");
            arg->v_string = (char *)SCM_BYTEVECTOR_CONTENTS(object);
        }
        else
            // But when we're copying the contents of the string, the
            // null termination can be enforced here.
            arg->v_string = xstrndup((const char *)SCM_BYTEVECTOR_CONTENTS(object),
                                     SCM_BYTEVECTOR_LENGTH(object));
    }
    else if (scm_is_string(object)) {
        if (meta->pointer_type == GIG_DATA_LOCALE_STRING)
            arg->v_string = scm_to_locale_string(object);
        else
            arg->v_string = scm_to_utf8_string(object);
        LATER_FREE(arg->v_string);
    }
    else
        scm_wrong_type_arg_msg(subr, argpos, object, "string or bytevector");
}

static void
scm_to_c_pointer(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (scm_is_false(object) && meta->is_nullable)
        arg->v_pointer = NULL;
    else if (meta->gtype == G_TYPE_PRIV_C_ARRAY)
        scm_to_c_native_array(S2C_ARGS);
    else if (meta->pointer_type == GIG_DATA_CALLBACK) {
        if (scm_is_procedure(object)) {
            // Only a function call, which has a list of things to
            // free, ends.  Anything else may keep the callback.
            GIScopeType scope = (must_free != NULL) ? meta->scope : GI_SCOPE_TYPE_FOREVER;
            // One with a destroy notify, which guile-gi supplies, is
            // freed when C calls it, whatever its annotated scope.
            if (must_free != NULL && meta->destroy >= 0)
                scope = GI_SCOPE_TYPE_NOTIFIED;
            // The function's user data for it, which guile-gi
            // supplies, is passed back to it.
            arg->v_pointer = gig_callback_to_c(subr, meta->callable_info, object, scope,
                                               meta->closure >= 0);
            if (scope == GI_SCOPE_TYPE_CALL)
                scm_dynwind_unwind_handler(gig_callback_release, arg->v_pointer,
                                           SCM_F_WIND_EXPLICITLY);
        }
        else
            scm_wrong_type_arg_msg(subr, argpos, object, "a procedure");
    }
    else if (meta->gtype == G_TYPE_GTYPE)
        arg->v_size = scm_to_gtype_full(object, subr, argpos);
    else if ((meta->pointer_type == GIG_DATA_LIST || meta->pointer_type == GIG_DATA_SLIST)
             && scm_is_true(scm_list_p(object)))
        scm_to_c_list(S2C_ARGS);
    else if (scm_is_pointer(object))
        arg->v_pointer = scm_to_pointer(object);
    else if (scm_is_bytevector(object))
        arg->v_pointer = SCM_BYTEVECTOR_CONTENTS(object);
    else
        scm_wrong_type_arg_msg(subr, argpos, object, "a pointer");
}

// A GList or GSList from a Scheme list.
static void
scm_to_c_list(S2C_ARG_DECL)
{
    TRACE_S2C();
    bool is_double = (meta->pointer_type == GIG_DATA_LIST);
    size_t length = scm_c_length(object);
    GigTypeMeta item_meta = meta->params[0];
    // The elements are the callee's only with transfer everything.
    item_meta.transfer = (meta->transfer == GI_TRANSFER_EVERYTHING
                          ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING);

    // From the collector, so that nothing need free it if an element
    // can't be converted.  It holds only pointers to C memory, which it
    // needn't trace.  (A dynamic extent to free it in would also cut
    // short those of elements that are released when theirs ends, such
    // as GArrays and hash tables.)
    void **data = scm_gc_malloc_pointerless((length + 1) * sizeof(void *), "list elements");
    SCM iter = object;
    for (size_t i = 0; i < length; i++, iter = scm_cdr(iter)) {
        GIArgument _arg;
        size_t _size;
        memset(&_arg, 0, sizeof(_arg));
        gig_argument_scm_to_c(subr, argpos, &item_meta, scm_car(iter), must_free, &_arg, &_size);
        // Integers are stored in the pointers themselves.  8-bit ones
        // have the character types.
        GType fundamental = G_TYPE_FUNDAMENTAL(item_meta.gtype);
        if (item_meta.is_ptr)
            data[i] = _arg.v_pointer;
        else if (fundamental == G_TYPE_CHAR)
            data[i] = GINT_TO_POINTER(_arg.v_int8);
        else if (fundamental == G_TYPE_UCHAR)
            data[i] = GUINT_TO_POINTER(_arg.v_uint8);
        else if (fundamental == G_TYPE_INT && item_meta.item_size == 2)
            data[i] = GINT_TO_POINTER(_arg.v_int16);
        else if (fundamental == G_TYPE_INT && item_meta.item_size == 4)
            data[i] = GINT_TO_POINTER(_arg.v_int32);
        else if (fundamental == G_TYPE_UINT && item_meta.item_size == 2)
            data[i] = GUINT_TO_POINTER(_arg.v_uint16);
        else if (fundamental == G_TYPE_UINT && item_meta.item_size == 4)
            data[i] = GUINT_TO_POINTER(_arg.v_uint32);
        else if (fundamental == G_TYPE_BOOLEAN || fundamental == G_TYPE_ENUM
                 || fundamental == G_TYPE_FLAGS)
            data[i] = GINT_TO_POINTER(_arg.v_int);
        else
            data[i] = _arg.v_pointer;
    }

    if (length == 0)
        arg->v_pointer = NULL;
    else if (meta->transfer == GI_TRANSFER_NOTHING) {
        // The list stays ours, so make its nodes in one block that
        // can be released with free.
        if (is_double) {
            GList *nodes = xcalloc(length, sizeof(GList));
            for (size_t i = 0; i < length; i++) {
                nodes[i].data = data[i];
                nodes[i].next = (i + 1 < length) ? &nodes[i + 1] : NULL;
                nodes[i].prev = (i > 0) ? &nodes[i - 1] : NULL;
            }
            arg->v_pointer = LATER_FREE_CONTAINER(nodes);
        }
        else {
            GSList *nodes = xcalloc(length, sizeof(GSList));
            for (size_t i = 0; i < length; i++) {
                nodes[i].data = data[i];
                nodes[i].next = (i + 1 < length) ? &nodes[i + 1] : NULL;
            }
            arg->v_pointer = LATER_FREE_CONTAINER(nodes);
        }
    }
    else {
        // The callee frees the list, so GLib has to allocate it.
        if (is_double) {
            GList *list = NULL;
            for (size_t i = length; i > 0; i--)
                list = g_list_prepend(list, data[i - 1]);
            arg->v_pointer = list;
        }
        else {
            GSList *list = NULL;
            for (size_t i = length; i > 0; i--)
                list = g_slist_prepend(list, data[i - 1]);
            arg->v_pointer = list;
        }
    }
}

static void
scm_to_c_boxed(S2C_ARG_DECL)
{
    TRACE_S2C();
    GType t = meta->gtype;
    if (meta->is_nullable && scm_is_false(object)) {
        arg->v_pointer = NULL;
    }
    else if (t == G_TYPE_ARRAY)
        scm_to_c_garray(S2C_ARGS);
    else if (t == G_TYPE_BYTE_ARRAY)
        scm_to_c_byte_array(S2C_ARGS);
    else if (t == G_TYPE_PTR_ARRAY)
        scm_to_c_ptr_array(S2C_ARGS);
    else if (t == G_TYPE_HASH_TABLE)
        scm_to_c_ghashtable(S2C_ARGS);
    else if (!meta->is_ptr && !meta->is_caller_allocates)
        scm_misc_error("object->boxed",
                       "passing object ~S by value to a c function is not supported",
                       scm_list_1(scm_from_utf8_string(g_type_name(meta->gtype))));

    else {
        if (!gig_type_check_typed_object(object, gig_type_get_scheme_type(t)))
            scm_wrong_type_arg_msg(subr, argpos, object, g_type_name(t));
        arg->v_pointer = gig_type_peek_object(object);
        // The receiver, e.g. the caller of a callback that returns a
        // new GtkTreePath, frees what it is given; the Scheme object
        // keeps its own.
        if (meta->transfer == GI_TRANSFER_EVERYTHING && arg->v_pointer != NULL
            && G_TYPE_IS_BOXED(t) && !G_TYPE_IS_ABSTRACT(t))
            arg->v_pointer = g_boxed_copy(t, arg->v_pointer);
    }
}

static void
scm_to_c_object(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (meta->is_nullable && scm_is_false(object)) {
        arg->v_pointer = NULL;
    }
    else {
        if (!gig_type_check_typed_object(object, scm_from_gtype(meta->gtype)))
            scm_wrong_type_arg_msg(subr, argpos, object, g_type_name(meta->gtype));

        arg->v_pointer = gig_type_peek_object(object);
        // The receiver, e.g. the caller of a callback that returns a
        // new reference, takes a reference; the Scheme object keeps its
        // own.
        if (meta->transfer == GI_TRANSFER_EVERYTHING)
            g_object_ref(arg->v_pointer);
    }
}

// Instances of a fundamental type that a library introduces, such as
// GtkExpression, are reference counted with functions the typelib
// names; their Scheme classes keep those as their ref and unref slots.
static void
scm_to_c_fundamental_instance(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (meta->is_nullable && scm_is_false(object)) {
        arg->v_pointer = NULL;
        return;
    }
    if (!gig_type_check_typed_object(object, gig_type_get_scheme_type(meta->gtype)))
        scm_wrong_type_arg_msg(subr, argpos, object, g_type_name(meta->gtype));
    // With transfer everything the callee takes a reference, and the
    // Scheme object keeps its own.
    if (meta->transfer == GI_TRANSFER_EVERYTHING)
        arg->v_pointer = gig_type_ref_object(object);
    else
        arg->v_pointer = gig_type_peek_object(object);
}

// Plain structs without a GType are passed by pointer; the Scheme
// object owns the struct, so the callee may change it but not keep
// it.  An opaque struct may also be given as the raw pointer that a
// signal handler receives.
static void
scm_to_c_foreign_struct(S2C_ARG_DECL)
{
    TRACE_S2C();
    const GigForeignStruct *fs = meta->foreign_struct;
    if (meta->is_nullable && scm_is_false(object)) {
        arg->v_pointer = NULL;
        return;
    }
    if (!meta->is_ptr && !meta->is_caller_allocates)
        scm_misc_error(subr, "passing struct ~A by value to a C function is not supported",
                       scm_list_1(scm_from_utf8_string(gig_foreign_struct_c_name(fs))));
    if (meta->transfer == GI_TRANSFER_EVERYTHING && !gig_foreign_struct_is_opaque(fs)) {
        // The callee frees what it is given, so give it a copy.
        arg->v_pointer = xmemdup(gig_foreign_struct_peek(fs, object, subr, argpos),
                                 gig_foreign_struct_size(fs));
    }
    else
        arg->v_pointer = gig_foreign_struct_peek(fs, object, subr, argpos);
}

// A list or vector of plain structs, for a C array of the structs
// themselves (or of pointers to them).
static void
scm_to_c_native_foreign_struct_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    GigTypeMeta *item_meta = &meta->params[0];
    const GigForeignStruct *fs = item_meta->foreign_struct;
    SCM vec = object;
    if (scm_is_true(scm_list_p(object)))
        vec = scm_vector(object);
    if (!scm_is_vector(vec))
        scm_wrong_type_arg_msg(subr, argpos, object, "list or vector of structs");
    *size = scm_c_vector_length(vec);

    // Check every element first, so that nothing leaks on an error.
    for (size_t i = 0; i < *size; i++)
        gig_foreign_struct_peek(fs, scm_c_vector_ref(vec, i), subr, argpos);

    size_t n = *size + (meta->is_zero_terminated ? 1 : 0);
    if (item_meta->is_ptr) {
        void **ptrs = xcalloc(n, sizeof(void *));
        for (size_t i = 0; i < *size; i++)
            ptrs[i] = gig_foreign_struct_peek(fs, scm_c_vector_ref(vec, i), subr, argpos);
        arg->v_pointer = ptrs;
    }
    else {
        size_t item_size = gig_foreign_struct_size(fs);
        char *data = xcalloc(n, item_size);
        // Shallow copies: the strings in them stay owned by the
        // Scheme objects, which OBJECT keeps alive during the call.
        for (size_t i = 0; i < *size; i++)
            memcpy(data + i * item_size,
                   gig_foreign_struct_peek(fs, scm_c_vector_ref(vec, i), subr, argpos),
                   item_size);
        arg->v_pointer = data;
    }
    LATER_FREE_CONTAINER(arg->v_pointer);
}

static void
scm_to_c_variant(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (meta->is_nullable && scm_is_false(object)) {
        arg->v_pointer = NULL;
        return;
    }
    if (!SCM_IS_A_P(object, gig_type_get_scheme_type(G_TYPE_VARIANT)))
        scm_wrong_type_arg_msg(subr, argpos, object, "variant");
    arg->v_pointer = gig_type_peek_object(object);
    // The receiver takes a reference; the Scheme object keeps its own.
    if (meta->transfer == GI_TRANSFER_EVERYTHING && arg->v_pointer != NULL)
        g_variant_ref(arg->v_pointer);
}

static void
scm_to_c_native_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    GType item_type = meta->params[0].gtype;
    GType fundamental_item_type = G_TYPE_FUNDAMENTAL(item_type);

    if (item_type == G_TYPE_PRIV_C_ARRAY)
        scm_to_c_native_array_array(S2C_ARGS);
    else if (item_type == G_TYPE_BOOLEAN)
        scm_to_c_native_boolean_array(S2C_ARGS);
    else if (meta->params[0].is_unichar)
        scm_to_c_native_unichar_array(S2C_ARGS);
    else if (item_type == G_TYPE_CHAR
             || item_type == G_TYPE_UCHAR
             || item_type == G_TYPE_INT
             || item_type == G_TYPE_UINT
             || item_type == G_TYPE_INT64
             || item_type == G_TYPE_UINT64
             || item_type == G_TYPE_FLOAT || item_type == G_TYPE_DOUBLE)
        scm_to_c_native_immediate_array(S2C_ARGS);
    else if (item_type == G_TYPE_GTYPE)
        scm_to_c_native_gtype_array(S2C_ARGS);
    else if (item_type == G_TYPE_STRING)
        scm_to_c_native_string_array(S2C_ARGS);
    else if (item_type == G_TYPE_PRIV_FOREIGN_STRUCT)
        scm_to_c_native_foreign_struct_array(S2C_ARGS);
    else if (fundamental_item_type == G_TYPE_BOXED || item_type == G_TYPE_VARIANT
             || fundamental_item_type == G_TYPE_OBJECT || fundamental_item_type == G_TYPE_INTERFACE
             || fundamental_item_type == G_TYPE_ENUM || fundamental_item_type == G_TYPE_FLAGS)
        scm_to_c_native_interface_array(S2C_ARGS);
    else if (G_TYPE_IS_INSTANTIATABLE(fundamental_item_type))
        // Param specs, and fundamental instance types from libraries,
        // such as GskRenderNode.
        scm_to_c_native_instance_array(S2C_ARGS);
    else
        UNHANDLED;

    // The C function will read the whole fixed-size array.
    if (meta->length != GIG_ARRAY_SIZE_UNKNOWN && *size < meta->length)
        scm_misc_error(subr, "array argument ~S has ~A elements, but ~A are required",
                       scm_list_3(object, scm_from_size_t(*size),
                                  scm_from_size_t(meta->length)));
}

// An array of pointers to instances, from a list or vector of them,
// each converted as an argument of the element's type would be.
static void
scm_to_c_native_instance_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (scm_is_vector(object))
        object = scm_vector_to_list(object);
    if (!scm_is_true(scm_list_p(object)))
        scm_wrong_type_arg_msg(subr, argpos, object, "list or vector of instances");
    size_t length = scm_c_length(object);
    *size = length;
    // One more than asked for ends a zero-terminated array.
    void **ptrs = xcalloc(length + 1, sizeof(void *));
    arg->v_pointer = ptrs;
    LATER_FREE_CONTAINER(ptrs);
    GigTypeMeta item_meta = meta->params[0];
    item_meta.is_ptr = true;
    // The elements are the callee's only with transfer everything.
    item_meta.transfer = (meta->transfer == GI_TRANSFER_EVERYTHING
                          ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING);
    SCM iter = object;
    for (size_t i = 0; i < length; i++, iter = scm_cdr(iter)) {
        GIArgument _arg;
        size_t _size;
        memset(&_arg, 0, sizeof(_arg));
        gig_argument_scm_to_c(subr, argpos, &item_meta, scm_car(iter), must_free, &_arg, &_size);
        ptrs[i] = _arg.v_pointer;
    }
}

// An array of pointers to arrays, such as an array of GStrv, from a
// vector or list of what each of those arrays is made from.
static void
scm_to_c_native_array_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (scm_is_vector(object))
        object = scm_vector_to_list(object);
    if (!scm_is_true(scm_list_p(object)))
        scm_wrong_type_arg_msg(subr, argpos, object, "vector or list of arrays");

    size_t length = scm_c_length(object);
    GigTypeMeta item_meta = meta->params[0];
    // The inner arrays are the callee's only with transfer everything.
    item_meta.transfer = (meta->transfer == GI_TRANSFER_EVERYTHING
                          ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING);

    // One more element than asked for ends a zero-terminated array.
    void **array = xcalloc(length + 1, sizeof(void *));
    SCM iter = object;
    for (size_t i = 0; i < length; i++, iter = scm_cdr(iter)) {
        GIArgument _arg;
        size_t _size;
        memset(&_arg, 0, sizeof(_arg));
        gig_argument_scm_to_c(subr, argpos, &item_meta, scm_car(iter), must_free, &_arg, &_size);
        array[i] = _arg.v_pointer;
    }
    arg->v_pointer = LATER_FREE_CONTAINER(array);
    *size = length;
}

static void
scm_to_c_native_boolean_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    // For booleans, we expect a vector or list of booleans
    if (scm_is_true(scm_list_p(object)))
        object = scm_vector(object);
    if (!scm_is_vector(object))
        scm_wrong_type_arg_msg(subr, argpos, object, "vector or list of booleans");
    *size = scm_c_vector_length(object);
    if (meta->is_zero_terminated) {
        arg->v_pointer = xmalloc(sizeof(gboolean) * (*size + 1));
        ((gboolean *)arg->v_pointer)[*size] = 0;
        LATER_FREE_CONTAINER(arg->v_pointer);
    }
    else {
        arg->v_pointer = xmalloc(sizeof(gboolean) * *size);
        LATER_FREE_CONTAINER(arg->v_pointer);
    }
    for (size_t i = 0; i < *size; i++)
        ((gboolean *)(arg->v_pointer))[i] = (gboolean)scm_is_true(scm_c_vector_ref(object, i));
}

static void
scm_to_c_native_unichar_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    // When asked to convert an SCM to an array of unichars,
    // we expect that SCM to be a string.
    if (!scm_is_string(object))
        scm_wrong_type_arg_msg(subr, argpos, object, "string");
    *size = scm_c_string_length(object);
    if (meta->is_zero_terminated) {
        arg->v_pointer = xmalloc(sizeof(gunichar) * (*size + 1));
        ((gunichar *)arg->v_pointer)[*size] = 0;
        LATER_FREE_CONTAINER(arg->v_pointer);
    }
    else {
        arg->v_pointer = xmalloc(sizeof(gunichar) * *size);
        LATER_FREE_CONTAINER(arg->v_pointer);
    }
    for (size_t i = 0; i < *size; i++)
        ((gunichar *)(arg->v_pointer))[i] = (gunichar)SCM_CHAR(scm_c_string_ref(object, i));
}

static void
scm_to_c_native_immediate_array(S2C_ARG_DECL)
{
    TRACE_S2C();
#define FUNC_NAME "%object->c-native-immediate-array-arg"
    // IMMEDIATE TYPES.  It seems only double, and 8 and 32-bit
    // integer arrays are ever used. Sometimes deep copy.  Sometimes
    // zero terminated.

    size_t item_size = gig_meta_real_item_size(&meta->params[0]);
    assert(item_size != 0);

    if (scm_is_bytevector(object)) {
        *size = SCM_BYTEVECTOR_LENGTH(object) / item_size;
        // The receiver frees an array it takes, so it gets a copy.
        if (meta->transfer != GI_TRANSFER_NOTHING) {
            if (meta->is_zero_terminated) {
                size_t len = SCM_BYTEVECTOR_LENGTH(object);
                // Note, null terminated here.
                arg->v_pointer = xcalloc(*size + 1, item_size);
                memcpy(arg->v_pointer, SCM_BYTEVECTOR_CONTENTS(object), len);
            }
            else {
                arg->v_pointer = xmemdup(SCM_BYTEVECTOR_CONTENTS(object),
                                         SCM_BYTEVECTOR_LENGTH(object));
            }
        }
        else {
            if (meta->is_zero_terminated) {
                size_t len = SCM_BYTEVECTOR_LENGTH(object);
                // Adding null terminator element.
                arg->v_pointer = xcalloc(*size + 1, item_size);
                LATER_FREE_CONTAINER(arg->v_pointer);
                memcpy(arg->v_pointer, SCM_BYTEVECTOR_CONTENTS(object), len);
            }
            else
                // The fast path
                arg->v_pointer = SCM_BYTEVECTOR_CONTENTS(object);

        }
    }
    else if (scm_is_true(scm_list_p(object)) || scm_is_vector(object)) {
        // The slow path: a list or vector of numbers, each converted
        // and checked as an argument of the element's type would be.
        if (scm_is_vector(object))
            object = scm_vector_to_list(object);
        size_t length = scm_c_length(object);
        GigTypeMeta item_meta = meta->params[0];
        // One more element than asked for ends a zero-terminated array.
        char *array = xcalloc(length + 1, item_size);
        scm_dynwind_begin(0);
        scm_dynwind_unwind_handler(free, array, 0);
        SCM iter = object;
        for (size_t i = 0; i < length; i++, iter = scm_cdr(iter)) {
            GIArgument _arg;
            size_t _size;
            memset(&_arg, 0, sizeof(_arg));
            gig_argument_scm_to_c(subr, argpos, &item_meta, scm_car(iter), NULL, &_arg, &_size);
            // Every member of a GIArgument starts at its beginning.
            memcpy(array + i * item_size, &_arg, item_size);
        }
        scm_dynwind_end();
        *size = length;
        arg->v_pointer = LATER_FREE_CONTAINER(array);
    }
    else
        scm_wrong_type_arg_msg(subr, argpos, object, "bytevector, list or vector of numbers");
#undef FUNC_NAME
}

// How to convert the elements of a GArray or GPtrArray of META to the
// C array that it copies them from, which is freed at once, so it
// must be newly allocated.  Elements that own something, such as
// strings and objects, belong to the receiver only with transfer
// everything, and are freed after the call otherwise.
static GigTypeMeta
array_contents_meta(const GigTypeMeta *meta)
{
    GigTypeMeta _meta = *meta;
    const GigTypeMeta *item = &meta->params[0];
    GType fundamental = G_TYPE_FUNDAMENTAL(item->gtype);
    bool owns = (item->is_ptr || item->gtype == G_TYPE_STRING || fundamental == G_TYPE_OBJECT
                 || fundamental == G_TYPE_INTERFACE || fundamental == G_TYPE_BOXED
                 || fundamental == G_TYPE_VARIANT);

    _meta.gtype = G_TYPE_PRIV_C_ARRAY;
    if (!owns)
        _meta.transfer = GI_TRANSFER_EVERYTHING;
    else if (_meta.transfer == GI_TRANSFER_NOTHING)
        _meta.transfer = GI_TRANSFER_CONTAINER;
    return _meta;
}

static void
scm_to_c_byte_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (scm_is_bytevector(object)) {
        void *contents = SCM_BYTEVECTOR_CONTENTS(object);
        size_t len = SCM_BYTEVECTOR_LENGTH(object);
        *size = len;
        // The bytevector's storage belongs to Guile, so GLib always
        // gets its own copy.
        arg->v_pointer = g_byte_array_new_take(xmemdup(contents, len), len);
        later_unref(must_free, meta, (void (*)(void *))g_byte_array_unref, arg->v_pointer);
    }
    else
        scm_wrong_type_arg_msg(subr, argpos, object, "bytevector");
}

static void
scm_to_c_ptr_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    GIArgument _arg;
    GigTypeMeta _meta = array_contents_meta(meta);

    // Make a C array from this SCM.
    gig_argument_scm_to_c(subr, argpos, &_meta, object, must_free, &_arg, size);

    // Move the pointers inside of the C array into a GPtrArray.
    GPtrArray *ptrarray = g_ptr_array_new();
    for (size_t i = 0; i < *size; i++)
        g_ptr_array_add(ptrarray, ((void **)(_arg.v_pointer))[i]);
    arg->v_pointer = ptrarray;
    assert(arg->v_pointer != NULL);

    // Free the C array without clobbering the pointers it used to
    // contain.
    free(_arg.v_pointer);
    later_unref(must_free, meta, (void (*)(void *))g_ptr_array_unref, ptrarray);
}

typedef enum _gig_hash_key_type
{
    GIG_HASH_INVALID,
    GIG_HASH_INT,               // signed, stored in the pointer
    GIG_HASH_UINT,              // unsigned, stored in the pointer
    GIG_HASH_INT64,             // 64-bit, stored by reference
    GIG_HASH_REAL,
    GIG_HASH_STRING,
    GIG_HASH_POINTER
} GigHashKeyType;

// Whether a GHashTable stores keys or values of type META as
// pointers to them.  Element types such as GObject aren't pointer
// types in the typelib, but are stored as pointers all the same.
static bool
hash_stores_pointer(const GigTypeMeta *meta)
{
    GType fundamental = G_TYPE_FUNDAMENTAL(meta->gtype);
    return (meta->is_ptr || fundamental == G_TYPE_OBJECT || fundamental == G_TYPE_INTERFACE
            || fundamental == G_TYPE_BOXED || fundamental == G_TYPE_VARIANT
            || fundamental == G_TYPE_PARAM || fundamental == G_TYPE_POINTER
            || G_TYPE_IS_INSTANTIATABLE(fundamental));
}

// This procedure converts a GHashTable's key or value to a
// GIArgument.
static void
c_hash_pointer_to_arg(GigTypeMeta *meta, void **p, GIArgument *arg)
{
    if (!hash_stores_pointer(meta)) {
        GType fundamental = G_TYPE_FUNDAMENTAL(meta->gtype);
        if (meta->gtype == G_TYPE_INT && meta->item_size <= 4) {
            // 4-byte INT types are packed into the pointer storage,
            // but with intptr_t sign extension.
            int x = GPOINTER_TO_INT(p);
            if (meta->item_size == 1)
                arg->v_int8 = x;
            else if (meta->item_size == 2)
                arg->v_int16 = x;
            else if (meta->item_size == 4)
                arg->v_int32 = x;
            else
                assert_not_reached();
        }
        // As are unsigned integers (and unichars), booleans, enums and
        // flags, as GUINT_TO_POINTER and GINT_TO_POINTER store them.
        else if (meta->gtype == G_TYPE_UINT && meta->item_size <= 4) {
            unsigned x = GPOINTER_TO_UINT(p);
            if (meta->item_size == 1)
                arg->v_uint8 = x;
            else if (meta->item_size == 2)
                arg->v_uint16 = x;
            else if (meta->item_size == 4)
                arg->v_uint32 = x;
            else
                assert_not_reached();
        }
        else if (meta->gtype == G_TYPE_CHAR)
            arg->v_int8 = GPOINTER_TO_INT(p);
        else if (meta->gtype == G_TYPE_UCHAR)
            arg->v_uint8 = GPOINTER_TO_UINT(p);
        else if (meta->gtype == G_TYPE_BOOLEAN)
            arg->v_boolean = GPOINTER_TO_INT(p);
        else if (fundamental == G_TYPE_ENUM)
            arg->v_int32 = GPOINTER_TO_INT(p);
        else if (fundamental == G_TYPE_FLAGS)
            arg->v_uint32 = GPOINTER_TO_UINT(p);
        // 8-byte INT, INT64, DOUBLE and FLOAT are stored by
        // reference, even if they would fit in a pointer.
        else if (meta->gtype == G_TYPE_INT || meta->gtype == G_TYPE_INT64)
            arg->v_int64 = *(int64_t *)p;
        else if (meta->gtype == G_TYPE_UINT || meta->gtype == G_TYPE_UINT64)
            arg->v_uint64 = *(uint64_t *)p;
        else if (meta->gtype == G_TYPE_FLOAT)
            arg->v_float = *(float *)p;
        else if (meta->gtype == G_TYPE_DOUBLE)
            arg->v_double = *(double *)p;
    }
    else {
        if (meta->gtype == G_TYPE_STRING)
            arg->v_string = (char *)p;
        else
            arg->v_pointer = p;
    }
}

// This procedure converts a GIArgument to a gpointer to be used as a
// GHashTable's key or value.
static void *
arg_to_c_hash_pointer(GigTypeMeta *meta, GigHashKeyType key_type, GIArgument *arg)
{
    GType fundamental = G_TYPE_FUNDAMENTAL(meta->gtype);
    if (key_type == GIG_HASH_INT) {
        // GHashTables apparently expect that negative integers have
        // intptr_t sign extension.
        if (meta->gtype == G_TYPE_CHAR)
            return GINT_TO_POINTER(arg->v_int8);
        else if (meta->gtype == G_TYPE_BOOLEAN)
            return GINT_TO_POINTER(arg->v_boolean);
        else if (fundamental == G_TYPE_ENUM)
            return GINT_TO_POINTER(arg->v_int);
        else if (meta->item_size == 1)
            return GINT_TO_POINTER(arg->v_int8);
        else if (meta->item_size == 2)
            return GINT_TO_POINTER(arg->v_int16);
        else if (meta->item_size == 4)
            return GINT_TO_POINTER(arg->v_int32);
        else
            assert_not_reached();
    }
    else if (key_type == GIG_HASH_UINT) {
        // And unsigned ones zero extension, as GUINT_TO_POINTER does.
        if (meta->gtype == G_TYPE_UCHAR)
            return GUINT_TO_POINTER(arg->v_uint8);
        else if (fundamental == G_TYPE_FLAGS)
            return GUINT_TO_POINTER(arg->v_uint);
        else if (meta->item_size == 1)
            return GUINT_TO_POINTER(arg->v_uint8);
        else if (meta->item_size == 2)
            return GUINT_TO_POINTER(arg->v_uint16);
        else if (meta->item_size == 4)
            return GUINT_TO_POINTER(arg->v_uint32);
        else
            assert_not_reached();
    }
    else if (key_type == GIG_HASH_INT64) {
        // GHashTables expect int64_t to be passed by reference, even
        // if they fit in a pointer.
        if (meta->gtype == G_TYPE_INT || meta->gtype == G_TYPE_INT64) {
            int64_t *p = xmalloc(sizeof(int64_t));
            *p = arg->v_int64;
            return p;
        }
        else if (meta->gtype == G_TYPE_UINT || meta->gtype == G_TYPE_UINT64) {
            uint64_t *p = xmalloc(sizeof(uint64_t));
            *p = arg->v_uint64;
            return p;
        }
    }
    else if (key_type == GIG_HASH_REAL) {
        // GHashTables expect double and float to be passed by
        // reference, even if they fit in a pointer.
        if (meta->gtype == G_TYPE_DOUBLE) {
            double *p = xmalloc(sizeof(double));
            *p = arg->v_double;
            return p;
        }
        else if (meta->gtype == G_TYPE_FLOAT) {
            float *p = xmalloc(sizeof(float));
            *p = arg->v_float;
            return p;
        }
        else
            assert_not_reached();
    }
    // else is GIG_HASH_STRING or GIG_HASH_POINTER which don't require
    // special handling.
    return arg->v_pointer;
}

// GLib has hash and equality functions for doubles stored by
// reference, but not for floats.
static unsigned
float_hash(const void *p)
{
    double d = *(const float *)p;
    return g_double_hash(&d);
}

static gboolean
float_equal(const void *a, const void *b)
{
    return *(const float *)a == *(const float *)b;
}

// Keys and values are converted as owned, so objects are referenced.
static void
unref_if_object(void *p)
{
    if (G_IS_OBJECT(p))
        g_object_unref(p);
}

// Whether keys or values of type META are boxed values, which a hash
// table holds copies of.
static bool
hash_holds_boxed_copy(const GigTypeMeta *meta)
{
    GType t = meta->gtype;
    return (G_TYPE_FUNDAMENTAL(t) == G_TYPE_BOXED && G_TYPE_IS_BOXED(t) && !G_TYPE_IS_ABSTRACT(t)
            && t != G_TYPE_ARRAY && t != G_TYPE_PTR_ARRAY && t != G_TYPE_BYTE_ARRAY
            && t != G_TYPE_HASH_TABLE);
}

// The boxed copies in hash tables that guile-gi made, and their types,
// which the tables' destroy function needs.  A reference counted type
// may give the same pointer for each copy.
typedef struct
{
    GType type;
    unsigned count;
} HashBoxedCopy;

static GMutex hash_boxed_lock;
static GHashTable *hash_boxed_copies = NULL;

static void *
hash_boxed_copy(GType type, void *p)
{
    void *copy = g_boxed_copy(type, p);
    g_mutex_lock(&hash_boxed_lock);
    if (hash_boxed_copies == NULL)
        hash_boxed_copies = g_hash_table_new_full(NULL, NULL, NULL, free);
    HashBoxedCopy *entry = g_hash_table_lookup(hash_boxed_copies, copy);
    if (entry == NULL) {
        entry = xcalloc(1, sizeof(HashBoxedCopy));
        entry->type = type;
        g_hash_table_insert(hash_boxed_copies, copy, entry);
    }
    entry->count++;
    g_mutex_unlock(&hash_boxed_lock);
    return copy;
}

static void
hash_boxed_free(void *copy)
{
    GType type = G_TYPE_INVALID;
    g_mutex_lock(&hash_boxed_lock);
    HashBoxedCopy *entry = hash_boxed_copies ? g_hash_table_lookup(hash_boxed_copies, copy) : NULL;
    if (entry != NULL) {
        type = entry->type;
        if (--entry->count == 0)
            g_hash_table_remove(hash_boxed_copies, copy);
    }
    g_mutex_unlock(&hash_boxed_lock);
    if (type != G_TYPE_INVALID)
        g_boxed_free(type, copy);
}

static GDestroyNotify
hash_destroy_func(const GigTypeMeta *meta, GigHashKeyType storage)
{
    GType fundamental = G_TYPE_FUNDAMENTAL(meta->gtype);
    if (storage == GIG_HASH_INT64 || storage == GIG_HASH_REAL || storage == GIG_HASH_STRING)
        return free;
    if (fundamental == G_TYPE_OBJECT || fundamental == G_TYPE_INTERFACE)
        return unref_if_object;
    if (hash_holds_boxed_copy(meta))
        return hash_boxed_free;
    if (meta->gtype == G_TYPE_VARIANT)
        return (GDestroyNotify)g_variant_unref;
    return NULL;
}

// How a GHashTable stores keys or values of type META.
static GigHashKeyType
hash_storage(const GigTypeMeta *meta)
{
    if (hash_stores_pointer(meta))
        return (meta->gtype == G_TYPE_STRING) ? GIG_HASH_STRING : GIG_HASH_POINTER;

    GType type = meta->gtype;
    GType fundamental = G_TYPE_FUNDAMENTAL(type);
    if (type == G_TYPE_CHAR || type == G_TYPE_BOOLEAN || fundamental == G_TYPE_ENUM
        || (type == G_TYPE_INT && meta->item_size <= 4))
        return GIG_HASH_INT;
    if (type == G_TYPE_UCHAR || fundamental == G_TYPE_FLAGS
        || (type == G_TYPE_UINT && meta->item_size <= 4))
        return GIG_HASH_UINT;
    // 64-bit integers and reals are stored by reference, even if they
    // would fit in a pointer.
    if (type == G_TYPE_INT || type == G_TYPE_INT64 || type == G_TYPE_UINT || type == G_TYPE_UINT64)
        return GIG_HASH_INT64;
    if (type == G_TYPE_DOUBLE || type == G_TYPE_FLOAT)
        return GIG_HASH_REAL;
    return GIG_HASH_INVALID;
}

static SCM
hash_entry_cons(void *closure, SCM key, SCM value, SCM entries)
{
    (void)closure;
    return scm_cons(scm_cons(key, value), entries);
}

static void
scm_to_c_ghashtable(S2C_ARG_DECL)
{
    TRACE_S2C();
    GHashFunc hash_func;

    if (!scm_is_true(scm_hash_table_p(object)))
        scm_wrong_type_arg_msg(subr, argpos, object, "hash table");

    GEqualFunc equal_func;
    GigHashKeyType key_type = GIG_HASH_INVALID;
    GigHashKeyType val_type = GIG_HASH_INVALID;
    GDestroyNotify key_destroy_func = NULL;
    GDestroyNotify val_destroy_func = NULL;

    key_type = hash_storage(&meta->params[0]);
    val_type = hash_storage(&meta->params[1]);
    if (key_type == GIG_HASH_INVALID || val_type == GIG_HASH_INVALID)
        scm_misc_error("object->hashtable", "unsupported ~A type ~S",
                       scm_list_2(scm_from_utf8_string(key_type == GIG_HASH_INVALID
                                                       ? "key" : "value"),
                                  scm_from_utf8_string(g_type_name
                                                       (meta->params[key_type == GIG_HASH_INVALID
                                                                     ? 0 : 1].gtype))));

    switch (key_type) {
    case GIG_HASH_INT:
    case GIG_HASH_UINT:
        hash_func = g_direct_hash;
        equal_func = g_direct_equal;
        break;
    case GIG_HASH_INT64:
        hash_func = g_int64_hash;
        equal_func = g_int64_equal;
        break;
    case GIG_HASH_REAL:
        if (meta->params[0].gtype == G_TYPE_FLOAT) {
            hash_func = float_hash;
            equal_func = float_equal;
        }
        else {
            hash_func = g_double_hash;
            equal_func = g_double_equal;
        }
        break;
    case GIG_HASH_STRING:
        hash_func = g_str_hash;
        equal_func = g_str_equal;
        break;
    default:
        // All other pointer types are compared as pointers.
        hash_func = NULL;
        equal_func = NULL;
        break;
    }
    key_destroy_func = hash_destroy_func(&meta->params[0], key_type);
    val_destroy_func = hash_destroy_func(&meta->params[1], val_type);

    GHashTable *hash =
        g_hash_table_new_full(hash_func, equal_func, key_destroy_func, val_destroy_func);

    // The entries, through Guile's API rather than its buckets, whose
    // layout is Guile's own.
    SCM entries = scm_internal_hash_fold(hash_entry_cons, NULL, SCM_EOL, object);
    {
        for (SCM ls = entries; !scm_is_null(ls); ls = SCM_CDR(ls)) {
            SCM handle = scm_car(ls);
            GIArgument _keyval[2];
            SCM keyval[2];
            keyval[0] = scm_car(handle);
            keyval[1] = scm_cdr(handle);

            for (int j = 0; j < 2; j++) {
                size_t _size = GIG_ARRAY_SIZE_UNKNOWN;
                GigTypeMeta _meta = meta->params[j];
                bool boxed = hash_holds_boxed_copy(&_meta);
                if (boxed) {
                    // Stored as pointers, though the typelib doesn't
                    // say so, to copies that the table owns.
                    _meta.is_ptr = true;
                    _meta.transfer = GI_TRANSFER_NOTHING;
                }
                else
                    _meta.transfer = GI_TRANSFER_EVERYTHING;

                gig_argument_scm_to_c(subr, argpos, &_meta, keyval[j], must_free, &_keyval[j],
                                      &_size);
                if (boxed && _keyval[j].v_pointer != NULL)
                    _keyval[j].v_pointer = hash_boxed_copy(_meta.gtype, _keyval[j].v_pointer);
                _keyval[j].v_pointer =
                    arg_to_c_hash_pointer(&_meta, ((j == 0) ? key_type : val_type), &_keyval[j]);
            }
            g_hash_table_insert(hash, _keyval[0].v_pointer, _keyval[1].v_pointer);
        }
    }
    // A function argument with transfer none is ours to free once the
    // call, and the conversion of its outputs, is done: when the
    // dynwind context of the call ends.  (A callback's return value,
    // converted without a free list, must outlive the callback.)
    if (meta->transfer == GI_TRANSFER_NOTHING && must_free != NULL)
        scm_dynwind_unwind_handler((void (*)(void *))g_hash_table_unref, hash,
                                   SCM_F_WIND_EXPLICITLY);
    arg->v_pointer = hash;
}

static void
scm_to_c_native_gtype_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    if (scm_is_list(object))
        object = scm_vector(object);
    if (!scm_is_vector(object))
        scm_wrong_type_arg_msg(subr, argpos, object, "list or vector of gtype-ables");
    *size = scm_c_vector_length(object);
    if (meta->is_zero_terminated) {
        arg->v_pointer = xmalloc(sizeof(GType) * (*size + 1));
        ((GType *)arg->v_pointer)[*size] = 0;
        LATER_FREE_CONTAINER(arg->v_pointer);
    }
    else {
        arg->v_pointer = xmalloc(sizeof(GType) * *size);
        LATER_FREE_CONTAINER(arg->v_pointer);
    }
    for (size_t i = 0; i < *size; i++)
        ((GType *)(arg->v_pointer))[i] = scm_to_gtype(scm_c_vector_ref(object, i));
}

static void
scm_to_c_garray(S2C_ARG_DECL)
{
    TRACE_S2C();
    GIArgument _arg;
    GigTypeMeta _meta = array_contents_meta(meta);

    gig_argument_scm_to_c(subr, argpos, &_meta, object, must_free, &_arg, size);

    // item_size shares storage with pointer_type, so it isn't the
    // element size for strings and pointers.  And GArray tracks its own
    // allocation, so copy the elements in rather than replacing its data.
    GArray *array = g_array_sized_new(_meta.is_zero_terminated, FALSE,
                                      gig_meta_real_item_size(&_meta.params[0]), *size);
    g_array_append_vals(array, _arg.v_pointer, *size);
    free(_arg.v_pointer);
    arg->v_pointer = array;
    later_unref(must_free, meta, (void (*)(void *))g_array_unref, array);
}

static void
scm_to_c_native_interface_array(S2C_ARG_DECL)
{
    TRACE_S2C();
#define FUNC_NAME "%object->c-native-interface-array-arg"
    GType item_type = meta->params[0].gtype;
    GType fundamental_item_type = G_TYPE_FUNDAMENTAL(item_type);
    if (fundamental_item_type == G_TYPE_OBJECT || fundamental_item_type == G_TYPE_BOXED
        || fundamental_item_type == G_TYPE_INTERFACE || fundamental_item_type == G_TYPE_VARIANT) {
        // If we are a Struct or Object, we need to look up
        // our actual GType.
        if (scm_is_list(object))
            object = scm_vector(object);
        if (!scm_is_vector(object))
            scm_wrong_type_arg_msg(subr, argpos, object, "list or vector of objects");
        *size = scm_c_vector_length(object);
        // Objects are always stored as pointers, even when the
        // typelib doesn't say so, as for g_list_store_splice.
        if (meta->params[0].is_ptr || fundamental_item_type == G_TYPE_OBJECT
            || fundamental_item_type == G_TYPE_INTERFACE) {
            if (meta->is_zero_terminated) {
                arg->v_pointer = xmalloc(sizeof(void *) * (*size + 1));
                ((void **)arg->v_pointer)[*size] = 0;
            }
            else {
                arg->v_pointer = xmalloc(sizeof(void *) * *size);
            }
            LATER_FREE_CONTAINER(arg->v_pointer);
            for (size_t i = 0; i < *size; i++) {
                SCM elt = scm_c_vector_ref(object, i);
                if (!gig_type_check_typed_object(elt, gig_type_get_scheme_type(item_type)))
                    scm_wrong_type_arg_msg(subr, argpos, object, "vector of objects");
                void *p = gig_type_peek_object(elt);
                if (meta->transfer == GI_TRANSFER_EVERYTHING && p != NULL) {
                    if (fundamental_item_type == G_TYPE_BOXED) {
                        // The callee will release it with the type's
                        // free function, so copy it with the type's
                        // copy function.
                        ((void **)(arg->v_pointer))[i] = g_boxed_copy(item_type, p);
                    }
                    else if (fundamental_item_type == G_TYPE_VARIANT) {
                        ((void **)(arg->v_pointer))[i] = p;
                        g_variant_ref(p);
                    }
                    else {
                        ((void **)(arg->v_pointer))[i] = p;
                        g_object_ref(p);
                    }
                }
                else
                    ((void **)(arg->v_pointer))[i] = p;
            }
        }
        else {
            GigTypeMeta *item_meta = &meta->params[0];
            size_t real_item_size = gig_meta_real_item_size(item_meta);
            if (meta->is_zero_terminated)
                arg->v_pointer = xcalloc(*size + 1, real_item_size);
            else
                arg->v_pointer = xcalloc(*size, real_item_size);
            LATER_FREE_CONTAINER(arg->v_pointer);
            // The structs are stored by value, so copying them into
            // the array is all that's needed.
            for (size_t i = 0; i < *size; i++) {
                SCM elt = scm_c_vector_ref(object, i);
                void *p = NULL;
                if (gig_type_check_typed_object(elt, gig_type_get_scheme_type(item_type)))
                    p = gig_type_peek_object(elt);
                if (p == NULL)
                    scm_wrong_type_arg_msg(subr, argpos, object, "vector of structs");
                memcpy((char *)(arg->v_pointer) + i * real_item_size, p, real_item_size);
            }
        }
    }
    else if (fundamental_item_type == G_TYPE_ENUM || fundamental_item_type == G_TYPE_FLAGS) {
        if (scm_is_vector(object))
            object = scm_vector_to_list(object);
        if (scm_is_list(object)) {
            size_t length = scm_c_length(object);
            *size = length;
            int *ptr;
            if (meta->is_zero_terminated)
                ptr = xcalloc(length + 1, sizeof(int));
            else
                ptr = xcalloc(length, sizeof(int));
            arg->v_pointer = ptr;
            LATER_FREE_CONTAINER(ptr);
            SCM iter = object;
            // Each element is converted as a single argument is.
            SCM type = enum_class(&meta->params[0]);

            for (size_t i = 0; i < length; i++, iter = scm_cdr(iter))
                switch (fundamental_item_type) {
                case G_TYPE_ENUM:
                    ptr[i] = scm_to_enum_value(subr, argpos, type, scm_car(iter));
                    break;
                case G_TYPE_FLAGS:
                    ptr[i] = (int)scm_to_flags_value(subr, argpos, type, scm_car(iter));
                    break;
                }
        }
        else
            scm_wrong_type_arg_msg(subr, argpos, object, "list or vector of enums");
    }
    else {
        // Everything else is unhandled.
        UNHANDLED;
    }
#undef FUNC_NAME
}

static void
scm_to_c_native_string_array(S2C_ARG_DECL)
{
    TRACE_S2C();
    // This is a C array of string pointers, e.g. char **

    // We're adding a NULL termination to the list of strings
    // regardless of the value of array_is_zero_terminated, because it
    // does no harm.
    if (scm_is_vector(object)) {
        scm_t_array_handle handle;
        size_t len;
        ssize_t inc;
        const SCM *elt;

        elt = scm_vector_elements(object, &handle, &len, &inc);
        *size = len;
        char **strv = xcalloc(len + 1, sizeof(char *));
        LATER_FREE_CONTAINER(strv);

        for (size_t i = 0; i < len; i++, elt += inc) {
            if (meta->params[0].pointer_type == GIG_DATA_LOCALE_STRING)
                strv[i] = scm_to_locale_string(*elt);
            else
                strv[i] = scm_to_utf8_string(*elt);
            LATER_FREE(strv[i]);
        }
        strv[len] = NULL;
        arg->v_pointer = strv;

        scm_array_handle_release(&handle);
    }
    else if (scm_is_list(object)) {
        size_t len = scm_c_length(object);
        *size = len;
        char **strv = xcalloc(len + 1, sizeof(char *));
        LATER_FREE_CONTAINER(strv);
        SCM iter = object;
        for (size_t i = 0; i < len; i++) {
            SCM elt = scm_car(iter);
            if (meta->params[0].pointer_type == GIG_DATA_LOCALE_STRING)
                strv[i] = scm_to_locale_string(elt);
            else
                strv[i] = scm_to_utf8_string(elt);
            iter = scm_cdr(iter);
            LATER_FREE(strv[i]);
        }
        strv[len] = NULL;
        arg->v_pointer = strv;
    }
    else
        scm_wrong_type_arg_msg(subr, argpos, object, "list or vector of strings");
}

//////////////////////////////////////////////////////////
// CONVERTING GIARGUMENTS TO SCM OBJECTS
//////////////////////////////////////////////////////////


void
gig_argument_c_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    GType fundamental_type = G_TYPE_FUNDAMENTAL(meta->gtype);

    // Check this up front because arg may be unitialized when
    // returning void.
    if (fundamental_type == G_TYPE_NONE) {
        *object = SCM_UNSPECIFIED;
        return;
    }

    if (arg->v_pointer == NULL && meta->is_nullable) {
        *object = SCM_BOOL_F;
        return;
    }

    if (meta->gtype == G_TYPE_PRIV_FOREIGN_STRUCT) {
        c_foreign_struct_to_scm(C2S_ARGS);
        return;
    }

    switch (fundamental_type) {
    case G_TYPE_NONE:
        *object = SCM_UNSPECIFIED;
        break;
    case G_TYPE_INTERFACE:
        c_interface_to_scm(C2S_ARGS);
        break;
    case G_TYPE_CHAR:
    case G_TYPE_UCHAR:
        c_char_to_scm(C2S_ARGS);
        break;
    case G_TYPE_BOOLEAN:
        c_boolean_to_scm(C2S_ARGS);
        break;
    case G_TYPE_INT:
    case G_TYPE_UINT:
    case G_TYPE_LONG:
    case G_TYPE_ULONG:
    case G_TYPE_INT64:
    case G_TYPE_UINT64:
        c_integer_to_scm(C2S_ARGS);
        break;
    case G_TYPE_ENUM:
    case G_TYPE_FLAGS:
        c_enum_to_scm(C2S_ARGS);
        break;
    case G_TYPE_FLOAT:
    case G_TYPE_DOUBLE:
        c_real_to_scm(C2S_ARGS);
        break;
    case G_TYPE_STRING:
        c_string_to_scm(C2S_ARGS);
        break;
    case G_TYPE_POINTER:
        c_pointer_to_scm(C2S_ARGS);
        break;
    case G_TYPE_BOXED:
        c_boxed_to_scm(C2S_ARGS);
        break;
    case G_TYPE_PARAM:
        c_param_to_scm(C2S_ARGS);
        break;
    case G_TYPE_OBJECT:
        c_object_to_scm(C2S_ARGS);
        break;
    case G_TYPE_VARIANT:
        c_variant_to_scm(C2S_ARGS);
        break;
    default:
        // Fundamental instance types from libraries, e.g. GtkExpression.
        if (G_TYPE_IS_INSTANTIATABLE(fundamental_type))
            c_fundamental_instance_to_scm(C2S_ARGS);
        else
            UNHANDLED;
        break;
    }
}

static void
c_char_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (meta->gtype == G_TYPE_CHAR)
        *object = scm_from_int8(arg->v_int8);
    else if (meta->gtype == G_TYPE_UCHAR)
        *object = scm_from_uint8(arg->v_uint8);
}

static void
c_boolean_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    *object = scm_from_bool(arg->v_boolean);
}

static void
c_integer_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (meta->gtype == G_TYPE_INT) {
        switch (meta->item_size) {
        case 1:
            *object = scm_from_int8(arg->v_int8);
            break;
        case 2:
            *object = scm_from_int16(arg->v_int16);
            break;
        case 4:
            *object = scm_from_int32(arg->v_int32);
            break;
        case 8:
            *object = scm_from_int64(arg->v_int64);
            break;
        }
    }
    else if (meta->gtype == G_TYPE_UINT) {
        if (meta->is_unichar)
            *object = SCM_MAKE_CHAR(arg->v_uint32);
        else
            switch (meta->item_size) {
            case 1:
                *object = scm_from_uint8(arg->v_uint8);
                break;
            case 2:
                *object = scm_from_uint16(arg->v_uint16);
                break;
            case 4:
                *object = scm_from_uint32(arg->v_uint32);
                break;
            case 8:
                *object = scm_from_uint64(arg->v_uint64);
                break;
            }
    }
    else if (meta->gtype == G_TYPE_INT64)
        *object = scm_from_int64(arg->v_int64);
    else if (meta->gtype == G_TYPE_UINT64)
        *object = scm_from_uint64(arg->v_uint64);
    else
        UNHANDLED;
}

static void
c_real_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (meta->gtype == G_TYPE_FLOAT)
        *object = scm_from_double((double)arg->v_float);
    else if (meta->gtype == G_TYPE_DOUBLE)
        *object = scm_from_double(arg->v_double);
    else
        UNHANDLED;
}

static void
c_boxed_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (meta->gtype == G_TYPE_BYTE_ARRAY)
        c_byte_array_to_scm(C2S_ARGS);
    else if (meta->gtype == G_TYPE_ARRAY)
        c_garray_to_scm(C2S_ARGS);
    else if (meta->gtype == G_TYPE_PTR_ARRAY)
        c_gptrarray_to_scm(C2S_ARGS);
    else if (meta->gtype == G_TYPE_HASH_TABLE)
        c_ghashtable_to_scm(C2S_ARGS);
    else if (arg->v_pointer == NULL)
        // E.g. an output the C function didn't set.
        *object = SCM_BOOL_F;
    else
        *object = gig_type_transfer_object(meta->gtype, arg->v_pointer, meta->transfer);
}

static void
c_interface_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (arg->v_pointer == NULL) {
        *object = SCM_BOOL_F;
        return;
    }

    // If the argument has a more specialized type than the function
    // argument required, try to keep that more specialized type.
    GType orig_type = child_type(meta, arg);
    if (!gig_type_is_registered(orig_type))
        gig_type_define(orig_type);

    *object = gig_type_transfer_object(orig_type, arg->v_pointer, meta->transfer);
}

static void
c_object_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    // Typelibs often leave out (nullable), so this isn't an error.
    if (arg->v_pointer == NULL)
        *object = SCM_BOOL_F;
    else
        *object = gig_type_transfer_object(child_type(meta, arg), arg->v_pointer,
                                           meta->transfer);
}

static void
c_fundamental_instance_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    // Typelibs often leave out (nullable), so this isn't an error.
    if (arg->v_pointer == NULL) {
        *object = SCM_BOOL_F;
        return;
    }
    // gig_type_transfer_object takes the instance's own (most derived)
    // type and its class's ref and unref functions.
    *object = gig_type_transfer_object(meta->gtype, arg->v_pointer, meta->transfer);
}

// Plain structs are copied into a new Scheme object; opaque structs
// are wrapped, and valid only while C lends them.
static void
c_foreign_struct_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    const GigForeignStruct *fs = meta->foreign_struct;
    if (arg->v_pointer == NULL) {
        *object = SCM_BOOL_F;
        return;
    }
    *object = gig_foreign_struct_to_scm(fs, arg->v_pointer);
    if (meta->transfer == GI_TRANSFER_EVERYTHING && !gig_foreign_struct_is_opaque(fs)
        && !meta->is_caller_allocates) {
        g_free(arg->v_pointer);
        arg->v_pointer = NULL;
    }
}

static void
c_native_foreign_struct_array_to_scm(C2S_ARG_DECL, size_t length)
{
    TRACE_C2S();
    GigTypeMeta *item_meta = &meta->params[0];
    const GigForeignStruct *fs = item_meta->foreign_struct;
    size_t item_size = gig_foreign_struct_size(fs);

    if (arg->v_pointer == NULL)
        length = 0;
    *object = scm_c_make_vector(length, SCM_BOOL_F);
    for (size_t i = 0; i < length; i++) {
        void *item;
        if (item_meta->is_ptr)
            item = ((void **)arg->v_pointer)[i];
        else
            item = (char *)arg->v_pointer + i * item_size;
        scm_c_vector_set_x(*object, i, gig_foreign_struct_to_scm(fs, item));
        if (item_meta->is_ptr && meta->transfer == GI_TRANSFER_EVERYTHING
            && !gig_foreign_struct_is_opaque(fs))
            g_free(item);
    }
    if (meta->transfer != GI_TRANSFER_NOTHING) {
        g_free(arg->v_pointer);
        arg->v_pointer = NULL;
    }
}

static void
c_variant_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (arg->v_pointer == NULL)
        *object = SCM_BOOL_F;
    else
        *object = gig_type_transfer_object(meta->gtype, arg->v_pointer, meta->transfer);
}

static void
c_param_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (arg->v_pointer == NULL)
        *object = SCM_BOOL_F;
    else
        *object = gig_type_transfer_object(meta->gtype, arg->v_pointer, meta->transfer);
}

static void
c_enum_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    switch (G_TYPE_FUNDAMENTAL(meta->gtype)) {
    case G_TYPE_ENUM:
        if (meta->gtype == G_TYPE_ENUM)
            *object = gig_int_to_enum_with_info(arg->v_int32, meta->enum_info);
        else
            *object = gig_int_to_enum(arg->v_int32, meta->gtype);
        break;
    case G_TYPE_FLAGS:
        if (meta->gtype == G_TYPE_FLAGS)
            *object = gig_uint_to_flags_with_info(arg->v_uint32, meta->enum_info);
        else
            *object = gig_uint_to_flags(arg->v_uint32, meta->gtype);
        break;
    default:
        UNHANDLED;
    }
}

static void
c_string_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    // We can't transfer strings directly, since GObject and Guile use
    // different internal encodings.  So for GI_TRANSFER_EVERYTHGING,
    // we just free.
    if (meta->gtype == G_TYPE_STRING) {
        // NULL is #f, as for objects and boxed values, even when the
        // typelib doesn't say it may be: so it differs from "".
        if (!arg->v_string)
            *object = SCM_BOOL_F;
        else {
            if (meta->pointer_type == GIG_DATA_UTF8_STRING) {
                if (size != GIG_ARRAY_SIZE_UNKNOWN)
                    *object = scm_from_utf8_stringn(arg->v_string, size);
                else
                    *object = scm_from_utf8_string(arg->v_string);
            }
            else {
                if (size != GIG_ARRAY_SIZE_UNKNOWN)
                    *object = scm_from_locale_stringn(arg->v_string, size);
                else
                    *object = scm_from_locale_string(arg->v_string);
            }
            if (meta->transfer == GI_TRANSFER_EVERYTHING) {
                free(arg->v_string);
                arg->v_string = NULL;
            }
        }
    }
    else
        UNHANDLED;
}

#if 0
static void
c_array_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (meta->gtype == G_TYPE_LENGTH_CARRAY)
        meta->length = size;
    if (meta->gtype == G_TYPE_LENGTH_CARRAY
        || meta->gtype == G_TYPE_FIXED_SIZE_CARRAY || meta->gtype == G_TYPE_ZERO_TERMINATED_CARRAY)
        c_native_array_to_scm(C2S_ARGS);
    else if (meta->gtype == G_TYPE_PTR_ARRAY)
        c_gptrarray_to_scm(C2S_ARGS);
    else
        UNHANDLED;
}
#endif

static void
c_native_array_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    size_t length;

    // A function that fails may leave an output array unset, and an
    // empty array may be NULL: both are empty arrays.
    if (arg->v_pointer == NULL)
        length = 0;
    else if (meta->length != GIG_ARRAY_SIZE_UNKNOWN)
        length = meta->length;
    else if (meta->is_zero_terminated)
        length = zero_terminated_array_length(meta, arg);
    else
        length = size;
    if (length == 0 && meta->is_nullable) {
        *object = SCM_BOOL_F;
        return;
    }

#define TRANSFER(_type,_short_type)                                     \
    do {                                                                \
        size_t sz;                                                       \
        if (!g_size_checked_mul(&sz, length, gig_meta_real_item_size(&meta->params[0])) || sz == G_MAXSIZE) \
            scm_misc_error(subr, "array size overflow", SCM_EOL);       \
        /* scm_take_*vector needs memory from the collector: memory   */ \
        /* from malloc would never be freed.  So the elements are     */ \
        /* copied, and the array freed if it is the receiver's, with  */ \
        /* transfer container as with everything.                     */ \
        if (sz == 0)                                                    \
            *object = scm_make_ ## _short_type ## vector (scm_from_int(0), scm_from_int(0)); \
        else {                                                          \
            void *copy = scm_gc_malloc_pointerless(sz, "array");        \
            memcpy(copy, arg->v_pointer, sz);                           \
            *object = scm_take_ ## _short_type ## vector((_type *)copy, length); \
        }                                                               \
        if (meta->transfer != GI_TRANSFER_NOTHING) {                    \
            free(arg->v_pointer);                                       \
            arg->v_pointer = NULL;                                      \
        }                                                               \
    } while(0)

    GType item_type = meta->params[0].gtype;
    if (item_type == G_TYPE_PRIV_FOREIGN_STRUCT) {
        c_native_foreign_struct_array_to_scm(C2S_ARGS, length);
        return;
    }
    if (item_type == G_TYPE_PRIV_C_ARRAY) {
        // An array of pointers to arrays, such as an array of GStrv:
        // a vector of what each of those arrays converts to.
        GigTypeMeta item_meta = meta->params[0];
        item_meta.transfer = (meta->transfer == GI_TRANSFER_EVERYTHING
                              ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING);
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        for (size_t k = 0; k < length; k++) {
            GIArgument _arg;
            SCM element = SCM_BOOL_F;
            GigTypeMeta element_meta = item_meta;
            _arg.v_pointer = ((void **)(arg->v_pointer))[k];
            gig_argument_c_to_scm(subr, argpos, &element_meta, &_arg, &element,
                                  GIG_ARRAY_SIZE_UNKNOWN);
            scm_c_vector_set_x(*object, k, element);
        }
        if (meta->transfer != GI_TRANSFER_NOTHING && arg->v_pointer != NULL) {
            free(arg->v_pointer);
            arg->v_pointer = NULL;
        }
        return;
    }
    if (G_TYPE_IS_INSTANTIATABLE(G_TYPE_FUNDAMENTAL(item_type))
        || G_TYPE_FUNDAMENTAL(item_type) == G_TYPE_INTERFACE) {
        // Objects, param specs and fundamental instances are always
        // stored as pointers, even when the typelib doesn't say so, as
        // for GApplication's open signal.  They are the receiver's only
        // with transfer everything.
        GigTypeMeta item_meta = meta->params[0];
        item_meta.is_ptr = true;
        item_meta.transfer = (meta->transfer == GI_TRANSFER_EVERYTHING
                              ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING);
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        for (size_t k = 0; k < length; k++) {
            GIArgument _arg;
            SCM element = SCM_BOOL_F;
            _arg.v_pointer = ((void **)(arg->v_pointer))[k];
            gig_argument_c_to_scm(subr, argpos, &item_meta, &_arg, &element,
                                  GIG_ARRAY_SIZE_UNKNOWN);
            scm_c_vector_set_x(*object, k, element);
        }
        if (meta->transfer != GI_TRANSFER_NOTHING && arg->v_pointer != NULL) {
            free(arg->v_pointer);
            arg->v_pointer = NULL;
        }
        return;
    }
    if (item_type == G_TYPE_GTYPE) {
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        for (size_t k = 0; k < length; k++)
            scm_c_vector_set_x(*object, k, scm_from_gtype(((GType *)(arg->v_pointer))[k]));
        if (meta->transfer != GI_TRANSFER_NOTHING && arg->v_pointer != NULL) {
            free(arg->v_pointer);
            arg->v_pointer = NULL;
        }
        return;
    }
    if (G_TYPE_FUNDAMENTAL(item_type) == G_TYPE_ENUM
        || G_TYPE_FUNDAMENTAL(item_type) == G_TYPE_FLAGS) {
        // Enums and flags are stored as ints.
        GigTypeMeta item_meta = meta->params[0];
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        for (size_t k = 0; k < length; k++) {
            GIArgument _arg;
            SCM element = SCM_BOOL_F;
            memset(&_arg, 0, sizeof(_arg));
            _arg.v_int = ((int *)(arg->v_pointer))[k];
            gig_argument_c_to_scm(subr, argpos, &item_meta, &_arg, &element,
                                  GIG_ARRAY_SIZE_UNKNOWN);
            scm_c_vector_set_x(*object, k, element);
        }
        if (meta->transfer != GI_TRANSFER_NOTHING && arg->v_pointer != NULL) {
            free(arg->v_pointer);
            arg->v_pointer = NULL;
        }
        return;
    }
    switch (G_TYPE_FUNDAMENTAL(item_type)) {
    case G_TYPE_CHAR:
        TRANSFER(gint8, s8);
        break;
    case G_TYPE_UCHAR:
        TRANSFER(guint8, u8);
        break;
    case G_TYPE_INT:
#define DO_TRANSFER(n, m)                       \
        case n:                                 \
            TRANSFER(gint ## m, s ## m);        \
            break;

        switch (meta->params[0].item_size) {
            DO_TRANSFER(1, 8);
            DO_TRANSFER(2, 16);
            DO_TRANSFER(4, 32);
            DO_TRANSFER(8, 64);
        default:
            UNHANDLED;
        }
#undef DO_TRANSFER
        break;
    case G_TYPE_UINT:
#define DO_TRANSFER(n, m)                       \
        case n:                                 \
            TRANSFER(guint ## m, u ## m);       \
            break;

        if (meta->params[0].is_unichar) {
            *object = scm_c_make_string(length, SCM_MAKE_CHAR(0));
            for (size_t k = 0; k < length; k++)
                scm_c_string_set_x(*object, k, SCM_MAKE_CHAR(((gunichar *)(arg->v_pointer))[k]));
            if (meta->transfer != GI_TRANSFER_NOTHING) {
                free(arg->v_pointer);
                arg->v_pointer = 0;
            }
        }
        else
            switch (meta->params[0].item_size) {
                DO_TRANSFER(1, 8);
                DO_TRANSFER(2, 16);
                DO_TRANSFER(4, 32);
                DO_TRANSFER(8, 64);
            default:
                UNHANDLED;
            }
        break;
#undef DO_TRANSFER
    case G_TYPE_INT64:
        TRANSFER(gint64, s64);
        break;
    case G_TYPE_UINT64:
        TRANSFER(guint64, u64);
        break;
    case G_TYPE_FLOAT:
        TRANSFER(gfloat, f32);
        break;
    case G_TYPE_DOUBLE:
        TRANSFER(gdouble, f64);
        break;
    case G_TYPE_BOOLEAN:
    {
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        scm_t_array_handle handle;
        size_t len;
        ssize_t inc;
        SCM *elt;
        elt = scm_vector_writable_elements(*object, &handle, &len, &inc);
        for (size_t k = 0; k < len; k++, elt += inc)
            *elt = ((gboolean *)(arg->v_pointer))[k] ? SCM_BOOL_T : SCM_BOOL_F;
        scm_array_handle_release(&handle);
        if (meta->transfer != GI_TRANSFER_NOTHING) {
            free(arg->v_pointer);
            arg->v_pointer = 0;
        }
        break;
    }
    case G_TYPE_BOXED:
    case G_TYPE_VARIANT:
    {
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        scm_t_array_handle handle;
        size_t len;
        ssize_t inc;
        SCM *elt;
        elt = scm_vector_writable_elements(*object, &handle, &len, &inc);

        if (arg->v_pointer == NULL)
            len = 0;

        GIArgument _arg = *arg;
        GigTypeMeta _meta = meta->params[0];

        if (item_type == G_TYPE_VALUE) {
            // value arrays are weird, man

            assert(meta->is_ptr);
            // The GValues live inside the array, so they must be
            // copied, never taken.
            _meta.transfer = GI_TRANSFER_NOTHING;
            for (size_t k = 0; k < len; k++, _arg.v_pointer += sizeof(GValue), elt += inc)
                gig_argument_c_to_scm(subr, argpos, &_meta, &_arg, elt, -1);
        }
        else {
            // this used to be the VARIANT conversion, but it turns out, that other boxed
            // types are packed just like this
            bool is_pointer = _meta.is_ptr;
            size_t stride = is_pointer ? sizeof(void *) : _meta.item_size;
            _meta.is_ptr = true;
            // Structs stored by value live inside the array, so they
            // must be copied, never taken.
            if (!is_pointer)
                _meta.transfer = GI_TRANSFER_NOTHING;
            uint8_t *iter = arg->v_pointer;

            for (size_t k = 0; k < len; k++, elt += inc, iter += stride) {
                if (is_pointer)
                    _arg.v_pointer = *(void **)iter;
                else
                    _arg.v_pointer = iter;
                gig_argument_c_to_scm(subr, argpos, &_meta, &_arg, elt, -1);
            }
        }

        scm_array_handle_release(&handle);

        if (meta->transfer == GI_TRANSFER_EVERYTHING) {
            free(arg->v_pointer);
            arg->v_pointer = 0;
        }
        break;
    }
    case G_TYPE_STRING:
    {
        *object = scm_c_make_vector(length, SCM_BOOL_F);
        scm_t_array_handle handle;
        size_t len;
        ssize_t inc;
        SCM *elt;

        elt = scm_vector_writable_elements(*object, &handle, &len, &inc);
        assert(len == length);

        for (size_t i = 0; i < length; i++, elt += inc) {
            char *str = ((char **)(arg->v_pointer))[i];
            if (str) {
                if (meta->params[0].pointer_type == GIG_DATA_UTF8_STRING)
                    *elt = scm_from_utf8_string(str);
                else
                    *elt = scm_from_locale_string(str);
            }
            if (meta->transfer == GI_TRANSFER_EVERYTHING) {
                free(((char **)(arg->v_pointer))[i]);
                ((char **)(arg->v_pointer))[i] = NULL;
            }
        }
        if (meta->transfer != GI_TRANSFER_NOTHING) {
            free(arg->v_pointer);
            arg->v_pointer = NULL;
        }
        scm_array_handle_release(&handle);
        break;
    }
    default:
        UNHANDLED;
    }
    assert(!SCM_UNBNDP(*object));
#undef TRANSFER
}

static void
c_byte_array_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    GByteArray *byte_array = arg->v_pointer;
    if (byte_array == NULL) {
        // An output that was left unset.
        *object = scm_c_make_bytevector(0);
        return;
    }
    *object = scm_c_make_bytevector(byte_array->len);
    memcpy(SCM_BYTEVECTOR_CONTENTS(*object), byte_array->data, byte_array->len);
    // With transfer none the array still belongs to the callee.
    if (meta->transfer != GI_TRANSFER_NOTHING)
        g_byte_array_unref(byte_array);
}

static void
deep_free(void *x)
{
    char *p = *(char **)x;
    free(p);
}

static void
c_garray_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    GigTypeMeta _meta = *meta;
    GIArgument _arg;
    GArray *array = arg->v_pointer;
    // An output that was left unset is an empty array.
    _arg.v_pointer = array ? array->data : NULL;
    _meta.gtype = G_TYPE_PRIV_C_ARRAY;
    _meta.length = array ? array->len : 0;
    // Objects and other instances are stored as pointers: with transfer
    // everything, their wrappers take the array's references, and the
    // conversion frees the elements' memory.
    GType item_fundamental = G_TYPE_FUNDAMENTAL(meta->params[0].gtype);
    bool take_instances = (meta->transfer == GI_TRANSFER_EVERYTHING && array != NULL
                           && (G_TYPE_IS_INSTANTIATABLE(item_fundamental)
                               || item_fundamental == G_TYPE_INTERFACE));
    // Otherwise the GArray retains ownership of the contents.
    _meta.transfer = take_instances ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING;

    size = _meta.length;

    c_native_array_to_scm(subr, argpos, &_meta, &_arg, object, size);
    if (array == NULL)
        return;

    // Since the GArray retained ownership of the contents, we free as
    // necessary here.
    if (take_instances)
        g_array_free(array, FALSE);
    else if (meta->transfer == GI_TRANSFER_EVERYTHING) {
        if (meta->params[0].gtype == G_TYPE_STRING)
            g_array_set_clear_func(array, deep_free);
        g_array_free(array, TRUE);
    }
    else if (meta->transfer == GI_TRANSFER_CONTAINER)
        g_array_free(array, FALSE);
}

static void
c_gptrarray_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    GigTypeMeta _meta = *meta;
    GIArgument _arg;
    GPtrArray *array = arg->v_pointer;
    // The elements of a GPtrArray are pointers, whatever their type;
    // the typelib only says so for some.
    GigTypeMeta item_meta = meta->params[0];
    if (G_TYPE_FUNDAMENTAL(item_meta.gtype) == G_TYPE_BOXED)
        item_meta.is_ptr = true;
    _meta.params = &item_meta;
    _meta.gtype = G_TYPE_PRIV_C_ARRAY;
    if (array == NULL) {
        // An output that was left unset is an empty array.
        _arg.v_pointer = NULL;
        _meta.length = 0;
        _meta.transfer = GI_TRANSFER_NOTHING;
        c_native_array_to_scm(subr, argpos, &_meta, &_arg, object, 0);
        return;
    }
    _meta.length = array->len;

    // Elements are ours only with transfer everything.
    _meta.transfer = (meta->transfer == GI_TRANSFER_EVERYTHING
                      ? GI_TRANSFER_EVERYTHING : GI_TRANSFER_NOTHING);

    // Convert a copy of the pointer array.  With transfer everything
    // the conversion consumes the copy; otherwise free it here.
    size = array->len;
    void *copy = xmemdup(array->pdata, array->len * sizeof(void *));
    _arg.v_pointer = copy;
    c_native_array_to_scm(subr, argpos, &_meta, &_arg, object, size);
    if (_meta.transfer == GI_TRANSFER_NOTHING)
        free(copy);

    // With transfer none the GPtrArray still belongs to the callee.
    // Otherwise release it, but not its elements: they were either
    // taken above or still belong to the callee.
    if (meta->transfer != GI_TRANSFER_NOTHING)
        g_free(g_ptr_array_free(array, FALSE));
}

static void
c_ghashtable_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    GHashTable *hash = arg->v_pointer;
    GHashTableIter iter;
    void *key, *value;

    // E.g. an output that the C function didn't set: like unset array
    // outputs, an empty table.
    if (hash == NULL) {
        *object = scm_c_make_hash_table(0);
        return;
    }

    *object = scm_c_make_hash_table(g_hash_table_size(hash));

    g_hash_table_iter_init(&iter, hash);
    while (g_hash_table_iter_next(&iter, &key, &value)) {
        SCM keyval[2];
        for (int i = 0; i < 2; i++) {
            GigTypeMeta _meta = meta->params[i];
            GIArgument _arg;
            void *p = ((i == 0) ? key : value);

            // The table's own destroy functions, if any, release its
            // keys and values when it is unreffed below, so convert
            // copies.
            _meta.transfer = GI_TRANSFER_NOTHING;

            c_hash_pointer_to_arg(&_meta, p, &_arg);

            size_t _size = GIG_ARRAY_SIZE_UNKNOWN;
            gig_argument_c_to_scm(subr, argpos, &_meta, &_arg, &keyval[i], _size);
        }
        scm_hash_set_x(*object, keyval[0], keyval[1]);
    }
    if (meta->transfer != GI_TRANSFER_NOTHING)
        g_hash_table_unref(hash);
}

// Sets ARG to an element of a GList or GSList, DATA: integers are
// stored in the pointers themselves, as scm_to_c_list stores them, and
// are read back as integers: reading one through v_pointer as a smaller
// integer is wrong on a big-endian system.
static void
list_data_to_arg(GigTypeMeta *item_meta, void *data, GIArgument *arg)
{
    GType fundamental = G_TYPE_FUNDAMENTAL(item_meta->gtype);
    memset(arg, 0, sizeof(*arg));
    if (item_meta->is_ptr)
        arg->v_pointer = data;
    else if (fundamental == G_TYPE_CHAR)
        arg->v_int8 = (gint8)GPOINTER_TO_INT(data);
    else if (fundamental == G_TYPE_UCHAR)
        arg->v_uint8 = (guint8)GPOINTER_TO_UINT(data);
    else if (fundamental == G_TYPE_INT && item_meta->item_size == 2)
        arg->v_int16 = (gint16)GPOINTER_TO_INT(data);
    else if (fundamental == G_TYPE_INT && item_meta->item_size == 4)
        arg->v_int32 = GPOINTER_TO_INT(data);
    else if (fundamental == G_TYPE_UINT && item_meta->item_size == 2)
        arg->v_uint16 = (guint16)GPOINTER_TO_UINT(data);
    else if (fundamental == G_TYPE_UINT && item_meta->item_size == 4)
        arg->v_uint32 = GPOINTER_TO_UINT(data);
    else if (fundamental == G_TYPE_BOOLEAN || fundamental == G_TYPE_ENUM
             || fundamental == G_TYPE_FLAGS)
        arg->v_int = GPOINTER_TO_INT(data);
    else
        arg->v_pointer = data;
}

static void
c_list_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    // Actual conversion
    GSList *slist = arg->v_pointer;
    size_t length = g_slist_length(slist);
    *object = scm_make_list(scm_from_size_t(length), SCM_UNDEFINED);

    for (SCM out_iter = *object; slist != NULL;
         slist = g_slist_next(slist), out_iter = scm_cdr(out_iter)) {
        GIArgument _arg;
        SCM _obj;
        list_data_to_arg(&meta->params[0], slist->data, &_arg);
        gig_argument_c_to_scm(subr, argpos, &meta->params[0], &_arg, &_obj,
                              GIG_ARRAY_SIZE_UNKNOWN);
        scm_set_car_x(out_iter, _obj);
    }
    if (meta->transfer != GI_TRANSFER_NOTHING) {
        if (meta->pointer_type == GIG_DATA_LIST)
            g_list_free(arg->v_pointer);
        else
            g_slist_free(arg->v_pointer);
        arg->v_pointer = NULL;
    }
}

static void
c_pointer_to_scm(C2S_ARG_DECL)
{
    TRACE_C2S();
    if (meta->gtype == G_TYPE_PRIV_C_ARRAY) {
        // The length of this array is this call's.  META describes the
        // argument for every call, so it must not be changed: a length
        // left in it would be required of the next array passed in.
        GigTypeMeta _meta = *meta;
        if (_meta.has_size)
            _meta.length = size;
        c_native_array_to_scm(subr, argpos, &_meta, arg, object, size);
    }
    else if (meta->gtype == G_TYPE_GTYPE)
        *object = scm_from_gtype(arg->v_size);
    else if (meta->pointer_type == GIG_DATA_CALLBACK) {
        void *cb = NULL;
        if (arg->v_pointer != NULL)
            cb = meta->is_ptr ? *(void **)arg->v_pointer : arg->v_pointer;
        if (cb == NULL)
            *object = SCM_BOOL_F;
        else
            *object = gig_callback_to_scm(subr, meta->callable_info, cb);
    }
    else if (meta->pointer_type == GIG_DATA_LIST || meta->pointer_type == GIG_DATA_SLIST)
        c_list_to_scm(C2S_ARGS);
    else if (size != GIG_ARRAY_SIZE_UNKNOWN) {
        SCM bv = scm_c_make_bytevector(size);
        memcpy(SCM_BYTEVECTOR_CONTENTS(bv), arg->v_pointer, size);
        *object = bv;
    }
    else
        *object = scm_from_pointer(arg->v_pointer, NULL);
}

#define SCONSTX(NAME) scm_permanent_object(scm_c_define(#NAME, scm_from_int(NAME)))
