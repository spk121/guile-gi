// Copyright (C) 2019, 2022 Michael L. Gran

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

#include <assert.h>
#include <stdarg.h>
#include <stdio.h>
#include <string.h>
#include "../core.h"
#include "../type.h"
#include "gig_arg_map_priv.h"
#include "gig_data_type.h"
//#include "gig_util_priv.h"

#define gig_debug_amap(...) gig_debug_internal(LOG_LEVEL_DEBUG, "amap", __VA_ARGS__)

const char dir_strings[GIG_ARG_DIRECTION_COUNT][9] = {
    [GIG_ARG_DIRECTION_VOID] = "void",
    [GIG_ARG_DIRECTION_INPUT] = "input",
    [GIG_ARG_DIRECTION_INOUT] = "inout",
    [GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT] = "prealloc",
    [GIG_ARG_DIRECTION_OUTPUT] = "output"
};

const char tuple_strings[GIG_ARG_TUPLE_COUNT][14] = {
    [GIG_ARG_TUPLE_SINGLETON] = "singleton",
    [GIG_ARG_TUPLE_ARRAY] = "array",
    [GIG_ARG_TUPLE_ARRAY_SIZE] = "array_size",
    [GIG_ARG_TUPLE_CALLBACK_DATA] = "callback_data"
};

const char presence_strings[GIG_ARG_PRESENCE_COUNT][9] = {
    [GIG_ARG_PRESENCE_REQUIRED] = "required",
    [GIG_ARG_PRESENCE_OPTIONAL] = "optional",
    [GIG_ARG_PRESENCE_IMPLICIT] = "implicit"
};

static GigArgMap *arg_map_allocate(size_t n);
static void arg_map_apply_function_info(GigArgMap *amap, GIFunctionInfo *func_info);
static void arg_map_determine_argument_presence(GigArgMap *amap, GIFunctionInfo *info,
                                                bool hide_data, bool data_supplied);
static void arg_map_compute_c_invoke_positions(GigArgMap *amap);
static void arg_map_compute_s_call_positions(GigArgMap *amap);
static void arg_map_entry_init(GigArgMapEntry *map);

static void
arg_map_entry_init(GigArgMapEntry *entry)
{
    memset(entry, 0, sizeof(GigArgMapEntry));
    entry->name = xstrdup("(uninitialized)");
}

static GigArgMap *amap_new(const char *name, GICallableInfo *function_info, bool from_scheme,
                           bool data_supplied);
static void arg_map_pass_structs_by_reference(GigArgMap *amap, GICallableInfo *info);

// Gather information on how to map Scheme arguments to C arguments,
// for a call from Scheme to C: guile-gi supplies the user data and
// destroy notify of callback arguments, and passes in/out structs by
// reference.
GigArgMap *
gig_amap_new(const char *name, GICallableInfo *function_info)
{
    return amap_new(name, function_info, true, false);
}

// For a Scheme procedure that C calls, which gets every argument but
// its own user data: it needs the user data of a C callback it is
// given, to call it.  DATA_SUPPLIED says that guile-gi supplied the
// user data that C passes back to the procedure, which then needn't
// be marked as such.
GigArgMap *
gig_amap_new_for_procedure(const char *name, GICallableInfo *function_info, bool data_supplied)
{
    return amap_new(name, function_info, false, data_supplied);
}

static GigArgMap *
amap_new(const char *name, GICallableInfo *function_info, bool from_scheme, bool data_supplied)
{
    GigArgMap *amap;
    size_t n;

    n = g_callable_info_get_n_args(function_info);
    amap = arg_map_allocate(n);
    free(amap->name);
    amap->name = xstrdup(g_base_info_get_name(function_info));
    arg_map_apply_function_info(amap, function_info);
    if (amap->is_invalid) {
        gig_amap_free(amap);
        return NULL;
    }
    if (from_scheme)
        arg_map_pass_structs_by_reference(amap, function_info);
    arg_map_determine_argument_presence(amap, function_info, from_scheme, data_supplied);
    arg_map_compute_c_invoke_positions(amap);
    arg_map_compute_s_call_positions(amap);
    gig_amap_dump(name, amap);
    return amap;
}

static bool
is_struct_by_value(GITypeInfo *type_info)
{
    if (g_type_info_get_tag(type_info) != GI_TYPE_TAG_INTERFACE
        || g_type_info_is_pointer(type_info))
        return false;
    GIBaseInfo *info = g_type_info_get_interface(type_info);
    GIInfoType type = g_base_info_get_type(info);
    g_base_info_unref(info);
    return type == GI_INFO_TYPE_STRUCT || type == GI_INFO_TYPE_UNION;
}

// A C function takes an in/out struct or union as a pointer to it,
// which it reads and writes.  Like a caller-allocated output, the
// caller's own struct is passed and changed in place, and the function
// doesn't keep or free it, whatever its transfer.
static void
arg_map_pass_structs_by_reference(GigArgMap *amap, GICallableInfo *info)
{
    for (size_t i = 0; i < amap->len; i++) {
        GigTypeMeta *meta = &amap->pdata[i].meta;
        if (!meta->is_in || !meta->is_out)
            continue;
        GIArgInfo *arg_info = g_callable_info_get_arg(info, i);
        GITypeInfo *type_info = g_arg_info_get_type(arg_info);
        if (is_struct_by_value(type_info)) {
            meta->is_caller_allocates = true;
            meta->transfer = GI_TRANSFER_NOTHING;
        }
        g_base_info_unref(type_info);
        g_base_info_unref(arg_info);
    }
}

static GigArgMap *
arg_map_allocate(size_t n)
{
    GigArgMap *amap;

    amap = xcalloc(1, sizeof(GigArgMap));
    amap->pdata = xcalloc(n, sizeof(GigArgMapEntry));
    amap->len = n;
    for (size_t i = 0; i < n; i++) {
        arg_map_entry_init(&amap->pdata[i]);
        amap->pdata[i].i = i;
    }
    arg_map_entry_init(&amap->return_val);

    return amap;
}

static void
arg_map_apply_function_info(GigArgMap *amap, GIFunctionInfo *func_info)
{
    int i, n;
    GIArgInfo *arg_info;

    n = amap->len;

    for (i = 0; i < n; i++) {
        arg_info = g_callable_info_get_arg(func_info, i);
        gig_type_meta_init_from_arg_info(&amap->pdata[i].meta, arg_info);
        free(amap->pdata[i].name);
        amap->pdata[i].name = xstrdup(g_base_info_get_name(arg_info));
        g_base_info_unref(arg_info);
        amap->is_invalid |= amap->pdata[i].meta.is_invalid;
    }

    gig_type_meta_init_from_callable_info(&amap->return_val.meta, func_info);
    free(amap->return_val.name);
    amap->return_val.name = xstrdup("%return");
    amap->is_invalid |= amap->return_val.meta.is_invalid;
}

static void
arg_map_determine_array_length_index(GigArgMap *amap, GigArgMapEntry *entry, GITypeInfo *info)
{
    if (entry->meta.gtype == G_TYPE_PRIV_C_ARRAY && entry->meta.has_size) {
        int idx = g_type_info_get_array_length(info);

        // The index comes from the typelib; don't trust it blindly.
        if (idx < 0 || idx >= amap->len) {
            gig_critical("%s: array length argument %d is out of range", amap->name, idx);
            entry->meta.has_size = false;
            return;
        }

        entry->tuple = GIG_ARG_TUPLE_ARRAY;
        entry->child = amap->pdata + idx;
        entry->child->tuple = GIG_ARG_TUPLE_ARRAY_SIZE;
        entry->child->presence = GIG_ARG_PRESENCE_IMPLICIT;
        entry->child->parent = entry;
        entry->child->is_s_output = 0;
    }
}

// Whether ENTRY is an input callback.
static bool
is_callback_input(GigArgMapEntry *entry)
{
    return (entry->meta.is_in && !entry->meta.is_out && entry->meta.gtype == G_TYPE_POINTER
            && entry->meta.pointer_type == GIG_DATA_CALLBACK);
}

// The user data and destroy notify of callback arguments aren't
// arguments in Scheme: a procedure keeps its own data, and guile-gi
// supplies them.
static void
arg_map_hide_callback_data(GigArgMap *amap)
{
    for (int i = 0; i < amap->len; i++) {
        GigArgMapEntry *entry = &amap->pdata[i];
        if (!is_callback_input(entry))
            continue;
        int data[2] = { entry->meta.closure, entry->meta.destroy };
        for (int k = 0; k < 2; k++)
            if (data[k] >= 0 && data[k] < amap->len && data[k] != i
                && amap->pdata[data[k]].meta.is_in && !amap->pdata[data[k]].meta.is_out) {
                amap->pdata[data[k]].tuple = GIG_ARG_TUPLE_CALLBACK_DATA;
                amap->pdata[data[k]].presence = GIG_ARG_PRESENCE_IMPLICIT;
            }
    }
}

// The user data that C passes back to a callback isn't an argument of
// the Scheme procedure that implements it, as it isn't an argument of
// the function that takes the callback.  The typelib usually marks it
// as its own closure.  Where it doesn't, as for GAsyncReadyCallback,
// it is the last argument, an untyped pointer, if guile-gi supplied
// it, DATA_SUPPLIED.
static void
arg_map_hide_own_user_data(GigArgMap *amap, GICallableInfo *info, bool data_supplied)
{
    if (g_base_info_get_type(info) != GI_INFO_TYPE_CALLBACK || amap->len == 0)
        return;
    GigArgMapEntry *data = NULL;
    for (int i = 0; i < amap->len; i++)
        if (amap->pdata[i].meta.closure == i)
            data = &amap->pdata[i];
    if (data == NULL && data_supplied) {
        GigArgMapEntry *last = &amap->pdata[amap->len - 1];
        if (last->meta.gtype == G_TYPE_POINTER && last->meta.pointer_type == GIG_DATA_VOID
            && last->meta.is_ptr)
            data = last;
    }
    if (data != NULL && data->meta.is_in && !data->meta.is_out) {
        data->tuple = GIG_ARG_TUPLE_CALLBACK_DATA;
        data->presence = GIG_ARG_PRESENCE_IMPLICIT;
    }
}

static void
arg_map_determine_argument_presence(GigArgMap *amap, GIFunctionInfo *info, bool hide_data,
                                    bool data_supplied)
{
    GigArgMapEntry *entry;
    bool opt_flag = true;
    int i, n;

    n = amap->len;

    for (i = 0; i < n; i++)
        amap->pdata[i].tuple = GIG_ARG_TUPLE_SINGLETON;
    if (hide_data)
        arg_map_hide_callback_data(amap);
    else
        arg_map_hide_own_user_data(amap, info, data_supplied);

    // may-be-null parameters at the end of the C call can be made
    // optional parameters in the gsubr call.
    for (i = n - 1; i >= 0; i--) {
        entry = &amap->pdata[i];
        if (entry->tuple == GIG_ARG_TUPLE_CALLBACK_DATA)
            continue;
        if (entry->meta.is_in || (entry->meta.is_out && entry->meta.is_caller_allocates)) {
            if (opt_flag && entry->meta.is_nullable)
                entry->presence = GIG_ARG_PRESENCE_OPTIONAL;
            else {
                entry->presence = GIG_ARG_PRESENCE_REQUIRED;
                opt_flag = false;
            }
        }
        else {
            entry->presence = GIG_ARG_PRESENCE_IMPLICIT;
        }
    }

    // In C, if there is an array defined as a pointer and a
    // length parameter, it becomes a single S parameter.
    for (i = 0; i < n; i++) {
        entry = amap->pdata + i;
        GIArgInfo *a = g_callable_info_get_arg(info, i);
        GITypeInfo *t = g_arg_info_get_type(a);
        arg_map_determine_array_length_index(amap, entry, t);
        g_base_info_unref(t);
        g_base_info_unref(a);
    }

    amap->return_val.tuple = GIG_ARG_TUPLE_SINGLETON;
    GITypeInfo *return_type = g_callable_info_get_return_type(info);
    arg_map_determine_array_length_index(amap, &amap->return_val, return_type);
    g_base_info_unref(return_type);
}

static void
arg_map_compute_c_invoke_positions(GigArgMap *amap)
{
    int i, n;
    GigArgMapEntry *entry;
    n = amap->len;

    int c_input_pos = 0;
    int c_output_pos = 0;
    for (i = 0; i < n; i++) {
        entry = &amap->pdata[i];

        // Here we find the positions of this argument in the
        // g_function_info_invoke call.  Also, some output parameters
        // require a SCM container to be passed in to the SCM GSubr
        // call.
        if (entry->meta.is_in && !entry->meta.is_out) {
            entry->s_direction = GIG_ARG_DIRECTION_INPUT;
            entry->is_c_input = 1;
            entry->c_input_pos = c_input_pos++;
        }
        else if (entry->meta.is_in && entry->meta.is_out) {
            entry->s_direction = GIG_ARG_DIRECTION_INOUT;
            entry->is_c_input = 1;
            entry->c_input_pos = c_input_pos++;
            entry->is_c_output = 1;
            entry->c_output_pos = c_output_pos++;
        }
        else if (entry->meta.is_out && entry->meta.is_caller_allocates) {
            entry->s_direction = GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT;
            entry->is_c_output = 1;
            entry->c_output_pos = c_output_pos++;
        }
        else {
            entry->s_direction = GIG_ARG_DIRECTION_OUTPUT;
            entry->is_c_output = 1;
            entry->c_output_pos = c_output_pos++;
        }
    }

    if (amap->return_val.meta.is_out)
        amap->return_val.s_direction = GIG_ARG_DIRECTION_OUTPUT;
    else
        amap->return_val.s_direction = GIG_ARG_DIRECTION_VOID;

    amap->c_input_len = c_input_pos;
    amap->c_output_len = c_output_pos;
}

static void
arg_map_compute_s_call_positions(GigArgMap *amap)
{
    int i, n;
    GigArgMapEntry *entry;
    n = amap->len;

    int s_input_pos = 0;
    int s_output_pos = 0;
    // We now can decide where these arguments appear in the SCM GSubr
    // call.
    for (i = 0; i < n; i++) {
        entry = &amap->pdata[i];

        // TODO: Why check entry->tuple instead of entry->presence?
        //       The latter appears to be buggy in some way.
        if (entry->tuple == GIG_ARG_TUPLE_ARRAY_SIZE
            || entry->tuple == GIG_ARG_TUPLE_CALLBACK_DATA)
            continue;

        switch (entry->s_direction) {
        case GIG_ARG_DIRECTION_INPUT:
        case GIG_ARG_DIRECTION_INOUT:
        case GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT:
            entry->is_s_input = 1;
            entry->s_input_pos = s_input_pos++;
            if (entry->presence == GIG_ARG_PRESENCE_REQUIRED)
                amap->s_input_req++;
            else if (entry->presence == GIG_ARG_PRESENCE_OPTIONAL)
                amap->s_input_opt++;

            if (entry->s_direction == GIG_ARG_DIRECTION_INPUT)
                break;
            /* fallthrough */
        case GIG_ARG_DIRECTION_OUTPUT:
            entry->is_s_output = 1;
            entry->s_output_pos = s_output_pos++;
            break;
        default:
            assert_not_reached();
        }
    }

    amap->s_output_len = s_output_pos;
    assert(amap->s_input_req + amap->s_input_opt == s_input_pos);
}

void
gig_amap_free(GigArgMap *amap)
{
    if (!amap)
        return;

    for (int i = 0; i < amap->len; i++) {
        gig_data_type_free(&amap->pdata[i].meta);
        free(amap->pdata[i].name);
    }
    gig_data_type_free(&amap->return_val.meta);
    free(amap->return_val.name);
    free(amap->pdata);
    free(amap->name);
    amap->pdata = NULL;
    free(amap);
}

// snprintf returns the length it would have written, so adding that
// to an offset can run past the buffer.  This appends, truncating.
static size_t
dump_append(char *buf, size_t bufsize, size_t len, const char *fmt, ...)
{
    if (len >= bufsize - 1)
        return len;
    va_list args;
    va_start(args, fmt);
    int n = vsnprintf(buf + len, bufsize - len, fmt, args);
    va_end(args);
    if (n < 0)
        return len;
    len += (size_t)n;
    return len < bufsize ? len : bufsize - 1;
}

void
gig_amap_dump(const char *name, const GigArgMap *amap)
{
    char s[100 * 3 + 20 * 4 + 1];
    size_t len;

    gig_debug_amap("%s - argument mapping", name ? name : amap->name);
    gig_debug_amap(" SCM inputs required: %d, optional: %d, outputs: %d", amap->s_input_req,
                   amap->s_input_opt, amap->s_output_len);
    gig_debug_amap(" C inputs: %d, outputs: %d", amap->c_input_len, amap->c_output_len);
    for (int i = 0; i < amap->len; i++) {
        const GigArgMapEntry *entry = &amap->pdata[i];
        len = dump_append(s, sizeof(s), 0, " Arg %d: '%s' %s",
                          i, entry->name, gig_type_meta_describe(&entry->meta));
        len = dump_append(s, sizeof(s), len, ", %s, %s, %s",
                          dir_strings[entry->s_direction],
                          tuple_strings[entry->tuple], presence_strings[entry->presence]);
        if (entry->is_c_input)
            len = dump_append(s, sizeof(s), len, ", C input %d", entry->c_input_pos);
        if (entry->is_c_output)
            len = dump_append(s, sizeof(s), len, ", C output %d", entry->c_output_pos);
        if (entry->is_s_input)
            len = dump_append(s, sizeof(s), len, ", SCM input %d", entry->s_input_pos);
        if (entry->is_s_output)
            len = dump_append(s, sizeof(s), len, ", SCM output %d", entry->s_output_pos);
        gig_debug_amap("%s", s);
        s[0] = '\0';

        if (amap->pdata[i].meta.n_params > 0) {
            GigTypeMeta *m2 = &amap->pdata[i].meta.params[0];
            len = dump_append(s, sizeof(s), 0, "    Item Type: %s", gig_type_meta_describe(m2));
            gig_debug_amap("%s", s);
            s[0] = '\0';
        }
    }
    if (amap->return_val.meta.gtype != G_TYPE_NONE) {
        const GigArgMapEntry *entry = &amap->return_val;
        len = dump_append(s, sizeof(s), 0, " Return: '%s' %s",
                          entry->name, gig_type_meta_describe(&entry->meta));
        len = dump_append(s, sizeof(s), len, ", %s, %s, %s",
                          dir_strings[entry->s_direction],
                          tuple_strings[entry->tuple], presence_strings[entry->presence]);
        gig_debug_amap("%s", s);
        s[0] = '\0';
        if (amap->return_val.meta.n_params > 0) {
            GigTypeMeta *m2 = &amap->return_val.meta.params[0];
            len = dump_append(s, sizeof(s), 0, "    Item Type: %s", gig_type_meta_describe(m2));
            gig_debug_amap("%s", s);
            s[0] = '\0';
        }
    }
}

void
gig_amap_s_input_count(const GigArgMap *amap, int *required, int *optional)
{
    assert(amap != NULL);
    assert(required != NULL);
    assert(optional != NULL);

    *required = amap->s_input_req;
    *optional = amap->s_input_opt;
}


GigArgMapEntry *
gig_amap_get_input_entry_by_s(GigArgMap *amap, int spos)
{
    int i = 0;

    assert(amap != NULL);

    while (i < amap->len) {
        if (amap->pdata[i].is_s_input && (amap->pdata[i].s_input_pos == spos)) {
            return &amap->pdata[i];
        }
        i++;
    }
    assert_not_reached();
    return NULL;
}

GigArgMapEntry *
gig_amap_get_output_entry_by_c(GigArgMap *amap, int cpos)
{
    assert(amap != NULL);

    int i = 0;
    while (i < amap->len) {
        if (amap->pdata[i].is_c_output && (amap->pdata[i].c_output_pos == cpos)) {
            return &amap->pdata[i];
        }
        i++;
    }
    gig_return_val_if_reached(NULL);
}

// If this output element is an array with another output element
// being its size, this returns TRUE and stores the index of the other
// argument.
bool
gig_amap_output_child_c(GigArgMap *amap, int c_output_pos, int *cinvoke_output_array_size_index)
{
    assert(amap != NULL);
    assert(cinvoke_output_array_size_index != NULL);

    int i = 0;
    while (i < amap->len) {
        if (amap->pdata[i].is_c_output && (amap->pdata[i].c_output_pos == c_output_pos)) {
            if (amap->pdata[i].child) {
                *cinvoke_output_array_size_index = amap->pdata[i].child->c_output_pos;
                return true;
            }
        }
        i++;
    }
    return false;
}

// Get the number of required and optional gsubr arguments for this
// gsubr call.
void
gig_amap_c_count(const GigArgMap *amap, int *c_input_len, int *c_output_len)
{
    assert(amap != NULL);
    assert(c_input_len != NULL);
    assert(c_output_len != NULL);

    *c_input_len = amap->c_input_len;
    *c_output_len = amap->c_output_len;
}

// For the gsubr argument at position INDEX, get the input and output
// index positions for this argument in the C function call.  Return
// TRUE if this gsubr argument is used in the C function call.

bool
gig_amap_input_s_2_input_c(const GigArgMap *amap, int s_input_pos, int *c_input_pos)
{
    assert(amap != NULL);
    assert(c_input_pos != NULL);

    int i = 0;
    while (i < amap->len) {
        if (amap->pdata[i].is_s_input && (amap->pdata[i].s_input_pos == s_input_pos)) {
            if (amap->pdata[i].is_c_input) {
                *c_input_pos = amap->pdata[i].c_input_pos;
                return true;
            }
            else
                return false;
        }
        i++;
    }
    gig_return_val_if_reached(false);
}

bool
gig_amap_input_s_2_output_c(const GigArgMap *amap, int s_input_pos, int *c_output_pos)
{
    assert(amap != NULL);
    assert(c_output_pos != NULL);

    int i = 0;
    while (i < amap->len) {
        if (amap->pdata[i].is_s_input && (amap->pdata[i].s_input_pos == s_input_pos)) {
            if (amap->pdata[i].is_c_output) {
                *c_output_pos = amap->pdata[i].c_output_pos;
                return true;
            }
            else
                return false;
        }
        i++;
    }
    gig_return_val_if_reached(false);
}

// For the gsubr argument at position INDEX, if it is an array whose
// length is supposed to be computed before the C function is invoked,
// return the input and output positions for the array size in the C
// function call.  Return TRUE if this gsubr argument's array size is
// used in the C function call.
bool
gig_amap_input_s_2_child_input_c(const GigArgMap *amap, int s_input_pos, int *c_input_pos)
{
    assert(amap != NULL);
    assert(c_input_pos != NULL);

    int i = 0;
    while (i < amap->len) {
        if (amap->pdata[i].is_s_input && (amap->pdata[i].s_input_pos == s_input_pos)) {
            GigArgMapEntry *child = amap->pdata[i].child;
            if (child) {
                if (child->is_c_input) {
                    *c_input_pos = child->c_input_pos;
                    return true;
                }
                else
                    return false;
            }
            else
                return false;
        }
        i++;
    }
    gig_return_val_if_reached(false);
}

bool
gig_amap_input_s_2_child_output_c(const GigArgMap *amap, int s_input_pos, int *c_output_pos)
{
    assert(amap != NULL);
    assert(c_output_pos != NULL);

    int i = 0;
    while (i < amap->len) {
        if (amap->pdata[i].is_s_input && (amap->pdata[i].s_input_pos == s_input_pos)) {
            GigArgMapEntry *child = amap->pdata[i].child;
            if (child) {
                if (child->is_c_output) {
                    *c_output_pos = child->c_output_pos;
                    return true;
                }
                else
                    return false;
            }
            else
                return false;
        }
        i++;
    }
    gig_return_val_if_reached(false);
}

////////////////////////////////////////////////////////////////

bool
gig_amap_input_i2c(const GigArgMap *amap, int i, int *cpos)
{
    if (i < 0 || i >= amap->len)
        gig_return_val_if_reached(false);
    if (!amap->pdata[i].is_c_input)
        return false;
    *cpos = amap->pdata[i].c_input_pos;
    return true;
}

bool
gig_amap_input_i2s(const GigArgMap *amap, int i, int *spos)
{
    if (i < 0 || i >= amap->len)
        gig_return_val_if_reached(FALSE);
    if (!amap->pdata[i].is_s_input)
        return false;
    *spos = amap->pdata[i].s_input_pos;
    return true;
}

bool
gig_amap_input_c2i(const GigArgMap *amap, int cpos, int *i)
{
    if (cpos < 0 || cpos >= amap->c_input_len) {
        gig_return_val_if_reached(FALSE);
    }
    int j = 0;
    while (j < amap->len) {
        if (amap->pdata[j].is_c_input && (amap->pdata[j].c_input_pos == cpos)) {
            *i = j;
            return true;
        }
        j++;
    }
    return false;
}


bool
gig_amap_input_s2i(const GigArgMap *amap, int spos, int *i)
{
    if (spos < 0 || spos >= amap->s_input_req + amap->s_input_opt) {
        gig_return_val_if_reached(FALSE);
    }
    int j = 0;
    while (j < amap->len) {
        if (amap->pdata[j].is_s_input && (amap->pdata[j].s_input_pos == spos)) {
            *i = j;
            return true;
        }
        j++;
    }
    return false;
}

bool
gig_amap_input_c2s(const GigArgMap *amap, int cpos, int *spos)
{
    if (cpos < 0 || cpos >= amap->c_input_len) {
        gig_return_val_if_reached(FALSE);
    }
    int j = 0;
    while (j < amap->len) {
        if (amap->pdata[j].is_c_input && (amap->pdata[j].c_input_pos == cpos)) {
            if (amap->pdata[j].is_s_input) {
                *spos = amap->pdata[j].s_input_pos;
                return true;
            }
            else {
                return false;
            }
        }
        j++;
    }
    return false;
}

bool
gig_amap_input_s2c(const GigArgMap *am, int spos, int *cpos)
{
    if (spos < 0 || spos >= am->s_input_req + am->s_input_opt) {
        gig_return_val_if_reached(FALSE);
    }
    int j = 0;
    while (j < am->len) {
        if (am->pdata[j].is_s_input && (am->pdata[j].s_input_pos == spos)) {
            if (am->pdata[j].is_c_input) {
                *cpos = am->pdata[j].c_input_pos;
                return true;
            }
            else
                return false;
        }
        j++;
    }
    return false;
}

////////////////////////////////////////////////////////////////

bool
gig_amap_output_i2c(const GigArgMap *amap, int i, int *cpos)
{
    if (i < 0 || i >= amap->len)
        gig_return_val_if_reached(false);
    if (!amap->pdata[i].is_c_output)
        return false;
    *cpos = amap->pdata[i].c_output_pos;
    return true;
}

bool
gig_amap_output_i2s(const GigArgMap *amap, int i, int *spos)
{
    if (i < 0 || i >= amap->len)
        gig_return_val_if_reached(false);
    if (!amap->pdata[i].is_s_output)
        return false;
    *spos = amap->pdata[i].s_output_pos;
    return true;
}

bool
gig_amap_output_c2i(const GigArgMap *amap, int cpos, int *i)
{
    if (cpos < 0 || cpos >= amap->c_output_len)
        gig_return_val_if_reached(false);
    int j = 0;
    while (j < amap->len) {
        if (amap->pdata[j].is_c_output && (amap->pdata[j].c_output_pos == cpos)) {
            *i = j;
            return true;
        }
        j++;
    }
    return false;
}


bool
gig_amap_output_s2i(const GigArgMap *amap, int spos, int *i)
{
    if (spos < 0 || spos >= amap->s_output_len)
        gig_return_val_if_reached(false);
    int j = 0;
    while (j < amap->len) {
        if (amap->pdata[j].is_s_output && (amap->pdata[j].s_output_pos == spos)) {
            *i = j;
            return true;
        }
        j++;
    }
    return false;
}

bool
gig_amap_output_c2s(const GigArgMap *amap, int cpos, int *spos)
{
    if (cpos < 0 || cpos >= amap->c_output_len)
        gig_return_val_if_reached(false);
    int j = 0;
    while (j < amap->len) {
        if (amap->pdata[j].is_c_output && (amap->pdata[j].c_output_pos == cpos)) {
            if (amap->pdata[j].is_s_output) {
                *spos = amap->pdata[j].s_output_pos;
                return true;
            }
            else
                return false;
        }
        j++;
    }
    return false;
}

bool
gig_amap_output_s2c(const GigArgMap *am, int spos, int *cpos)
{
    if (spos < 0 || spos >= am->s_output_len)
        gig_return_val_if_reached(false);
    int j = 0;
    while (j < am->len) {
        if (am->pdata[j].is_s_output && (am->pdata[j].s_output_pos == spos)) {
            if (am->pdata[j].is_c_output) {
                *cpos = am->pdata[j].c_output_pos;
                return true;
            }
            else
                return false;
        }
        j++;
    }
    return false;
}

// These decide what a call into C returns to Scheme; both the call
// itself (gig_args_store.c) and the documentation (gig_document.c) use
// them, so that the two agree.  They don't apply to Scheme callbacks
// called from C, whose outputs C expects to be filled in.
bool
gig_amap_return_is_returned(const GigArgMap *amap)
{
    return (amap->return_val.meta.gtype != G_TYPE_NONE && !amap->return_val.meta.is_skip);
}

bool
gig_amap_output_is_returned(const GigArgMap *amap, int cpos)
{
    int spos;
    if (!gig_amap_output_c2s(amap, cpos, &spos))
        return false;
    GigArgMapEntry *entry = gig_amap_get_output_entry_by_c((GigArgMap *)amap, cpos);
    // (skip) on an out or caller-allocated out parameter hides it; an
    // inout parameter's input is still needed, so it is kept.
    if (entry->meta.is_skip && entry->s_direction != GIG_ARG_DIRECTION_INOUT)
        return false;
    return true;
}

////////////////////////////////////////////////////////////////

bool
gig_amap_child_i(const GigArgMap *am, int i, int *ichild)
{
    if (am->pdata[i].child == NULL)
        return false;
    *ichild = am->pdata[i].child->i;
    return true;
}

bool
gig_amap_return_child_i(const GigArgMap *am, int *ichild)
{
    if (am->return_val.child == NULL)
        return false;
    *ichild = am->return_val.child->i;
    return true;
}

// Returns a list of all the GTypes in the arg map
GType *
gig_amap_get_gtype_list(GigArgMap *amap, size_t *len)
{
    size_t n = 0;
    GType *types = xcalloc((1 + amap->len) * 3, sizeof(GType));

    types[n++] = amap->return_val.meta.gtype;
    for (size_t i = 0; i < amap->return_val.meta.n_params; i++)
        types[n++] = amap->return_val.meta.params[i].gtype;
    for (int j = 0; j < amap->len; j++) {
        types[n++] = amap->pdata[j].meta.gtype;
        for (size_t i = 0; i < amap->pdata[j].meta.n_params; i++)
            types[n++] = amap->pdata[j].meta.params[i].gtype;
    }
    *len = n;
    return types;
}
