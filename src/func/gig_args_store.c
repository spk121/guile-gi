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

#include "../core.h"
#include "../type.h"
#include "gig_arg_map_priv.h"
#include "gig_args_store.h"
#include "gig_argument.h"
#include "gig_callback_priv.h"

static void
gig_callable_prepare_invoke(GigArgsStore *store, GigArgMap *amap, const char *name, GObject *self,
                            SCM args);
static void object_list_to_c_args(GigArgsStore *store, GigArgMap *amap, const char *subr,
                                  SCM s_args, GIArgument *in_args);
static void release_unused(GigArgsStore *store);
static void object_to_c_arg(GigArgMap *amap, int s, const char *name, SCM obj, GIArgument *in_args,
                            slist_t **free_list, GIArgument *out_args);
static void attach_destroy_notifies(GigArgMap *amap, GIArgument *in_args);
static void store_argument(int invoke_in, int invoke_out, bool inout,
                           GIArgument *arg, GIArgument *in_args, slist_t **free_list,
                           GIArgument *out_args);
static SCM gig_callable_return_value(GigArgMap *amap, const char *name, GObject *self, SCM args,
                                     bool ok, GIArgument *return_arg, GIArgument *in_args,
                                     GIArgument *out_args, slist_t **free_list,
                                     GIArgument *out_boxes);
static SCM convert_output_args(GigArgMap *amap, const char *func_name, GIArgument *in,
                               GIArgument *out, SCM output);
static GIArgument *find_output_arg(GigArgMapEntry *entry, GIArgument *in, GIArgument *out);
static void release_failed_outputs(GigArgMap *amap, const char *func_name, GIArgument *in,
                                   GIArgument *out);


GigArgsStore *
gig_args_store_new(size_t in_len, size_t out_len)
{
    GigArgsStore *store = xcalloc(1, sizeof(GigArgsStore));
    store->in_len = in_len;
    store->out_len = out_len;
    store->in_args = xcalloc(in_len + 1, sizeof(GIArgument));
    store->out_args = xcalloc(out_len, sizeof(GIArgument));
    store->out_boxes = xcalloc(out_len, sizeof(GIArgument));
    store->free_list = NULL;
    return store;
}

void
gig_args_store_mark_invoked(GigArgsStore *store)
{
    store->invoked = true;
}

void
gig_args_store_free(GigArgsStore *store)
{
    if (!store->invoked)
        release_unused(store);
    slist_free(&(store->free_list), free);
    free(store->out_boxes);
    free(store->out_args);
    free(store->in_args);
    free(store);
}

void
gig_args_store_initialize(GigArgsStore *store, GigArgMap *amap, const char *name, GObject *self,
                          SCM args)
{
    gig_callable_prepare_invoke(store, amap, name, self, args);
}

static void
gig_callable_prepare_invoke(GigArgsStore *store, GigArgMap *amap, const char *name, GObject *self,
                            SCM args)
{
    GIArgument *in_args = store->in_args;
    GIArgument *out_args = store->out_args;
    GIArgument *out_boxes = store->out_boxes;

    // Convert the scheme arguments into C.
    // For methods calls, the object gets inserted as the 1st argument.
    if (self != NULL)
        in_args[0].v_pointer = self;
    GIArgument *base = (self != NULL) ? &in_args[1] : in_args;
    store->amap = amap;
    store->in_base = base;
    object_list_to_c_args(store, amap, name, args, base);
    attach_destroy_notifies(amap, base);

    // Each output that C writes through a pointer, and that has no
    // storage yet, is given a box, an out_boxes entry, for C to write
    // its value into.  Sometimes GLib uses these out_args directly, and
    // sometimes it expects out_args->v_pointer to point to storage, so
    // every such output gets one, even when it isn't needed.  The one
    // exception is a caller-allocated output, a struct whose storage
    // the caller passes: if the caller left it out, as it may when it
    // is optional, it stays NULL, so that C skips it and its value is
    // #f.  A box is too small for the struct.
    for (unsigned i = 0; i < amap->c_output_len; i++)
        if (out_args[i].v_pointer == NULL
            && gig_amap_get_output_entry_by_c(amap, i)->s_direction
            != GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT)
            out_args[i].v_pointer = &out_boxes[i];
}

// Releases what VALUE, an argument of type META, gave C to own, for a
// call that wasn't made.  Elements that a GArray or a C array gave C
// are not released.
static void
release_for_c(GigTypeMeta *meta, GIArgument *value)
{
    void *p = value->v_pointer;
    GType t = meta->gtype;
    GType fundamental = G_TYPE_FUNDAMENTAL(t);

    if (p == NULL)
        return;
    if (t == G_TYPE_POINTER && meta->pointer_type == GIG_DATA_CALLBACK) {
        if (meta->scope == GI_SCOPE_TYPE_ASYNC || meta->scope == GI_SCOPE_TYPE_NOTIFIED)
            gig_callback_release(p);
        return;
    }
    if (meta->transfer == GI_TRANSFER_NOTHING)
        return;

    // Containers, which are C's with transfer container too.
    if (t == G_TYPE_HASH_TABLE)
        g_hash_table_unref(p);  // its destroy functions release the rest
    else if (t == G_TYPE_ARRAY)
        g_array_unref(p);
    else if (t == G_TYPE_PTR_ARRAY)
        g_ptr_array_unref(p);
    else if (t == G_TYPE_BYTE_ARRAY)
        g_byte_array_unref(p);
    else if (t == G_TYPE_POINTER
             && (meta->pointer_type == GIG_DATA_LIST || meta->pointer_type == GIG_DATA_SLIST)) {
        if (meta->transfer == GI_TRANSFER_EVERYTHING && meta->params[0].gtype == G_TYPE_STRING) {
            for (GSList *x = p; x != NULL; x = x->next)
                free(x->data);
        }
        if (meta->pointer_type == GIG_DATA_LIST)
            g_list_free(p);
        else
            g_slist_free(p);
    }
    else if (t == G_TYPE_PRIV_C_ARRAY) {
        // Arrays of strings always end with NULL.
        if (meta->transfer == GI_TRANSFER_EVERYTHING && meta->params[0].gtype == G_TYPE_STRING)
            for (char **str = p; *str != NULL; str++)
                free(*str);
        free(p);
    }
    else if (meta->transfer != GI_TRANSFER_EVERYTHING)
        return;
    // Values, which are C's only with transfer everything.
    else if (fundamental == G_TYPE_OBJECT || fundamental == G_TYPE_INTERFACE) {
        if (G_IS_OBJECT(p))
            g_object_unref(p);
    }
    else if (t == G_TYPE_VARIANT)
        g_variant_unref(p);
    else if (t == G_TYPE_STRING)
        free(p);
    else if (fundamental == G_TYPE_BOXED && meta->is_ptr && G_TYPE_IS_BOXED(t)
             && !G_TYPE_IS_ABSTRACT(t))
        g_boxed_free(t, p);
}

// For an argument that failed to convert, or a call that failed to be
// made: releases what the converted arguments gave C to own.
static void
release_unused(GigArgsStore *store)
{
    for (int s = 0; s < store->n_converted; s++) {
        GigArgMapEntry *entry = gig_amap_get_input_entry_by_s(store->amap, s);
        int c_in, c_out;
        if (!gig_amap_input_s2c(store->amap, s, &c_in))
            continue;
        GIArgument *value = &store->in_base[c_in];
        // An inout argument points to its value.
        if (gig_amap_input_s_2_output_c(store->amap, s, &c_out) && !entry->meta.is_caller_allocates)
            value = value->v_pointer;
        if (value != NULL)
            release_for_c(&entry->meta, value);
    }
}

// A callback with notified scope is freed when C calls its destroy
// notify.  Unless the caller passed their own user data or destroy
// notify, pass guile-gi's.
static void
attach_destroy_notifies(GigArgMap *amap, GIArgument *in_args)
{
    // Callbacks that share their user data and destroy notify, such as
    // the three of g_bus_own_name, are freed together.
    bool *done = xcalloc(amap->len + 1, sizeof(bool));
    void **ptrs = xcalloc(amap->len + 1, sizeof(void *));
    for (int i = 0; i < amap->len; i++) {
        GigTypeMeta *meta = &amap->pdata[i].meta;
        if (done[i] || !amap->pdata[i].is_c_input || meta->gtype != G_TYPE_POINTER
            || meta->pointer_type != GIG_DATA_CALLBACK
            || meta->closure < 0 || meta->closure >= amap->len
            || meta->destroy < 0 || meta->destroy >= amap->len)
            continue;
        GigArgMapEntry *data = &amap->pdata[meta->closure];
        GigArgMapEntry *destroy = &amap->pdata[meta->destroy];
        if (!data->is_c_input || !destroy->is_c_input)
            continue;
        size_t n = 0;
        for (int j = i; j < amap->len; j++) {
            GigTypeMeta *other = &amap->pdata[j].meta;
            if (amap->pdata[j].is_c_input && other->gtype == G_TYPE_POINTER
                && other->pointer_type == GIG_DATA_CALLBACK
                && other->closure == meta->closure && other->destroy == meta->destroy) {
                done[j] = true;
                if (in_args[amap->pdata[j].c_input_pos].v_pointer != NULL)
                    ptrs[n++] = in_args[amap->pdata[j].c_input_pos].v_pointer;
            }
        }
        GIArgument *c_data = &in_args[data->c_input_pos];
        GIArgument *c_destroy = &in_args[destroy->c_input_pos];
        if (n > 0 && c_data->v_pointer == NULL && c_destroy->v_pointer == NULL)
            gig_callback_take_destroy_notify(ptrs, n, &c_data->v_pointer,
                                             (GDestroyNotify *)&c_destroy->v_pointer);
    }
    free(ptrs);
    free(done);
}

static void
object_list_to_c_args(GigArgsStore *store, GigArgMap *amap, const char *subr, SCM s_args,
                      GIArgument *in_args)
{
    slist_t **free_list = &store->free_list;
    GIArgument *out_args = store->out_args;
    int args_count, required, optional;
    if (SCM_UNBNDP(s_args))
        args_count = 0;
    else
        args_count = scm_c_length(s_args);
    gig_amap_s_input_count(amap, &required, &optional);
    if (args_count < required || args_count > required + optional)
        scm_error_num_args_subr(subr);

    for (int i = 0; i < args_count; i++) {
        SCM obj = scm_c_list_ref(s_args, i);
        object_to_c_arg(amap, i, subr, obj, in_args, free_list, out_args);
        store->n_converted = i + 1;
    }
    return;
}

static void
object_to_c_arg(GigArgMap *amap, int s, const char *name, SCM obj, GIArgument *in_args,
                slist_t **free_list, GIArgument *out_args)
{
    // Convert an input scheme argument to a C invoke argument
    GIArgument arg;
    GigArgMapEntry *entry;
    size_t size;
    int c_invoke_in, c_invoke_out, c_child_invoke_in;
    bool is_in, is_out;
    bool inout;

    entry = gig_amap_get_input_entry_by_s(amap, s);
    gig_argument_scm_to_c(name, s, &entry->meta, obj, free_list, &arg, &size);

    // Store the converted argument.
    is_in = gig_amap_input_s2c(amap, s, &c_invoke_in);
    is_out = gig_amap_input_s_2_output_c(amap, s, &c_invoke_out);
    if (!is_in)
        c_invoke_in = -1;
    if (!is_out)
        c_invoke_out = -1;

    // Input/Output arguments have an extra implied level of
    // indirection, except a struct, which C is given the address of,
    // like a caller-allocated output.
    inout = is_in && is_out && !entry->meta.is_caller_allocates;
    if (is_in && is_out && !inout)
        memcpy(&out_args[c_invoke_out], &arg, sizeof(GIArgument));
    store_argument(c_invoke_in, c_invoke_out, inout, &arg, in_args, free_list, out_args);

    // If this argument is an array with an associated size, store the
    // array size as well.
    if (gig_amap_input_s_2_child_input_c(amap, s, &c_child_invoke_in)) {
        GigArgMapEntry *size_entry = entry->child;
        GIArgument size_arg;
        size_t dummy_size;
        int c_child_invoke_out, i_child;

        gig_argument_scm_to_c(name, s, &size_entry->meta, scm_from_size_t(size),
                              free_list, &size_arg, &dummy_size);

        is_in = gig_amap_input_c2i(amap, c_child_invoke_in, &i_child);
        is_out = gig_amap_output_i2c(amap, i_child, &c_child_invoke_out);
        assert(is_in);
        if (!is_out)
            c_child_invoke_out = -1;

        inout = is_in && is_out;
        store_argument(c_child_invoke_in, c_child_invoke_out, inout, &size_arg,
                       in_args, free_list, out_args);
    }
}

static void
store_argument(int invoke_in, int invoke_out, bool inout, GIArgument *arg,
               GIArgument *in_args, slist_t **free_list, GIArgument *out_args)
{
    if (invoke_in >= 0) {
        if (inout) {
            // C is given a pointer to a box holding the value.  The box,
            // not what it holds, is freed with the store, after the
            // output has been converted, whatever the transfer.
            void **dup = xmemdup(arg, sizeof(GIArgument));
            in_args[invoke_in].v_pointer = dup;
            slist_prepend(free_list, dup);

            out_args[invoke_out].v_pointer = NULL;
        }
        else {
            memcpy(&in_args[invoke_in], arg, sizeof(GIArgument));
        }
    }
    else if (invoke_out >= 0) {
        memcpy(&out_args[invoke_out], arg, sizeof(GIArgument));
    }
}

SCM
gig_args_store_return_value(GigArgsStore *store, GigArgMap *amap, const char *name, GObject *self,
                            SCM args, bool ok, GIArgument *return_arg)
{
    return
        gig_callable_return_value(amap, name, self, args, ok, return_arg,
                                  store->in_args, store->out_args,
                                  &(store->free_list), store->out_boxes);
}

static SCM
gig_callable_return_value(GigArgMap *amap, const char *name, GObject *self, SCM args, bool ok,
                          GIArgument *return_arg, GIArgument *in_args, GIArgument *out_args,
                          slist_t **free_list, GIArgument *out_boxes)
{
    SCM output = SCM_EOL;

    // Here is where I check to see if I used the allocated
    // output argument space created above.
    for (unsigned i = 0; i < amap->c_output_len; i++)
        if (out_args[i].v_pointer == &out_boxes[i])
            memcpy(&out_args[i], &out_boxes[i], sizeof(GIArgument));

    if (ok) {
        SCM s_return;
        size_t sz = -1;
        if (amap->return_val.meta.has_size) {
            // Read at the length argument's own width: a gint read as a
            // gsize is wrong on a big-endian system.
            GigArgMapEntry *size_entry = amap->return_val.child;
            GIArgument *size_arg = find_output_arg(size_entry, self ? &in_args[1] : in_args,
                                                   out_args);
            SCM s_size;
            gig_argument_c_to_scm(name, size_entry->i, &size_entry->meta, size_arg, &s_size, -1);
            sz = scm_is_unsigned_integer(s_size, 0, SIZE_MAX) ? scm_to_size_t(s_size) : 0;
        }

        // Convert even a skipped return value: that releases it if we
        // own it.
        gig_argument_c_to_scm(name, -1, &amap->return_val.meta, return_arg, &s_return, sz);
        if (scm_is_eq(s_return, SCM_UNSPECIFIED) || !gig_amap_return_is_returned(amap))
            output = SCM_EOL;
        else
            output = scm_list_1(s_return);


        if (self)
            output = convert_output_args(amap, name, &(in_args[1]), out_args, output);
        else
            output = convert_output_args(amap, name, in_args, out_args, output);
    }

    if (!ok) {
        release_failed_outputs(amap, name, self ? &in_args[1] : in_args, out_args);
        return SCM_UNDEFINED;
    }

    switch (scm_c_length(output)) {
    case 0:
        return SCM_UNSPECIFIED;
    case 1:
        return scm_car(output);
    default:
        return scm_values(output);
    }
}

// A function that fails may still have set some of its outputs, which
// are ours to release if it gave them with a transfer: converting them
// does that.  Outputs it left unset are zero, which converts to nothing.
// In/out and caller-allocated outputs hold what the caller gave, so
// they are left alone.
static void
release_failed_outputs(GigArgMap *amap, const char *func_name, GIArgument *in, GIArgument *out)
{
    for (int c_output_pos = 0; c_output_pos < amap->c_output_len; c_output_pos++) {
        GigArgMapEntry *entry = gig_amap_get_output_entry_by_c(amap, c_output_pos);
        if (entry->s_direction != GIG_ARG_DIRECTION_OUTPUT || entry->meta.transfer == GI_TRANSFER_NOTHING)
            continue;
        SCM obj;
        size_t size = GIG_ARRAY_SIZE_UNKNOWN;
        if (entry->child) {
            GIArgument *size_arg = find_output_arg(entry->child, in, out);
            gig_argument_c_to_scm(func_name, entry->child->i, &entry->child->meta, size_arg, &obj,
                                  -1);
            size = scm_is_unsigned_integer(obj, 0, SIZE_MAX) ? scm_to_size_t(obj) : 0;
        }
        gig_argument_c_to_scm(func_name, c_output_pos, &entry->meta, out + c_output_pos, &obj,
                              size);
    }
}

static SCM
convert_output_args(GigArgMap *amap, const char *func_name, GIArgument *in, GIArgument *out,
                    SCM output)
{
    gig_debug_transfer("%s - convert_output_args", func_name);
    int s_output_pos;

    for (int c_output_pos = 0; c_output_pos < amap->c_output_len; c_output_pos++) {
        if (!gig_amap_output_c2s(amap, c_output_pos, &s_output_pos))
            continue;

        GigArgMapEntry *entry = gig_amap_get_output_entry_by_c(amap, c_output_pos);
        // A skipped output is still converted, which releases it if we
        // own it, but it isn't returned.
        bool returned = gig_amap_output_is_returned(amap, c_output_pos);

        GIArgument *arg;
        arg = find_output_arg(entry, in, out);
        if (arg == NULL) {
            // An optional in/out argument that the caller left out, so
            // that C was passed NULL for it.  Its output is what the
            // caller would have got for passing #f.
            if (returned)
                output = scm_cons(entry->meta.is_nullable ? SCM_BOOL_F : SCM_UNSPECIFIED, output);
            continue;
        }

        SCM obj;
        size_t size = GIG_ARRAY_SIZE_UNKNOWN;

        if (entry->child) {
            // We need to know the size argument before we can process
            // this array argument.
            GigArgMapEntry *size_entry = entry->child;
            GIArgument *size_arg = find_output_arg(size_entry, in, out);
            gig_argument_c_to_scm(func_name, size_entry->i, &size_entry->meta, size_arg, &obj, -1);
            size = scm_is_unsigned_integer(obj, 0, SIZE_MAX) ? scm_to_size_t(obj) : 0;
        }

        gig_argument_c_to_scm(func_name, c_output_pos, &entry->meta, arg, &obj, size);
        if (returned)
            output = scm_cons(obj, output);
    }
    return scm_reverse_x(output, SCM_EOL);
}

static GIArgument *
find_output_arg(GigArgMapEntry *entry, GIArgument *in, GIArgument *out)
{
    switch (entry->s_direction) {
    case GIG_ARG_DIRECTION_INPUT:      // may happen with sizes of preallocated outputs
        return in + entry->c_input_pos;
    case GIG_ARG_DIRECTION_INOUT:
        if (entry->meta.is_caller_allocates)
            return out + entry->c_output_pos;
        return (in + entry->c_input_pos)->v_pointer;
    case GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT:
    case GIG_ARG_DIRECTION_OUTPUT:
        return out + entry->c_output_pos;
    default:
        assert_not_reached();
    }
}
