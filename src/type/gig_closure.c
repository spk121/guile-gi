// Copyright (C) 2022 Michael L. Gran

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

#include "gig_closure.h"
#include "gig_value.h"
#include "gig_type_priv.h"

typedef struct _GigClosure GigClosure;

struct _GigClosure
{
    GClosure closure;
    SCM callback;
    SCM inout_mask;
    // potential flags if we want to use marshal_data for various purposes
    // (e.g. storing signal info)
    uint16_t reserved;
};

static void *
invalidate_body(void *closure)
{
    GigClosure *pc = closure;
    SCM old_callback = pc->callback;
    pc->callback = SCM_BOOL_F;
    scm_gc_unprotect_object(old_callback);
    if (!SCM_UNBNDP(pc->inout_mask)) {
        SCM inout_mask = pc->inout_mask;
        pc->inout_mask = SCM_UNDEFINED;
        scm_gc_unprotect_object(inout_mask);
    }
    return NULL;
}

// GLib may invalidate a closure, as when a handler is disconnected or
// its object finalized, in a thread that isn't in Guile mode.
static void
_gig_closure_invalidate(void *data, GClosure *closure)
{
    (void)data;
    scm_with_guile(invalidate_body, closure);
}

struct marshal_args
{
    GClosure *closure;
    GValue *ret;
    unsigned n_params;
    const GValue *params;
};

static void
_gig_closure_marshal_inner(GClosure *closure, GValue *ret, unsigned n_params,
                           const GValue *params)
{
    GigClosure *pc = (GigClosure *)closure;
    SCM args = scm_make_list(scm_from_uint(n_params), SCM_UNDEFINED);

    SCM iter = args;
    for (unsigned i = 0; i < n_params; i++, iter = scm_cdr(iter))
        scm_set_car_x(iter, gig_value_as_scm(params + i, TRUE));
    SCM _ret = scm_apply_0(pc->callback, args);

    if (G_IS_VALUE(ret) && gig_value_from_scm(ret, scm_c_value_ref(_ret, 0)) != 0) {
        GType ret_type = G_VALUE_TYPE(ret);

        if (ret_type == G_TYPE_INVALID)
            scm_misc_error(NULL, "failed to convert return value to invalid type", SCM_EOL);
        else {
            const char *type_name = g_type_name(ret_type);
            if (type_name)
                scm_misc_error(NULL, "failed to convert value to ~S",
                               scm_list_1(scm_from_utf8_string(type_name)));
            else
                scm_misc_error(NULL, "failed to convert return value to bizarre unnamed type",
                               SCM_EOL);
        }
    }
    if (!SCM_UNBNDP(pc->inout_mask)) {
        size_t idx, nvalues = scm_c_nvalues(_ret), offset, length;
        ssize_t pos = 0, inc;
        scm_t_array_handle handle;
        const uint32_t *bits;
        idx = G_IS_VALUE(ret) ? 1 : 0;

        if (nvalues - idx > n_params)
            scm_misc_error(NULL, "~S returned more values than we can unpack",
                           scm_list_1(pc->callback));

        size_t bit_count = scm_c_bitvector_count(pc->inout_mask);
        if (bit_count == 0 && nvalues == 1)
            /* fast path */
            return;
        if (bit_count < nvalues - idx)
            scm_misc_error(NULL, "~S returned more values than we should unpack",
                           scm_list_1(pc->callback));
        if (bit_count > nvalues - idx)
            scm_misc_error(NULL, "~S returned less values than we should unpack",
                           scm_list_1(pc->callback));

        bits = scm_bitvector_elements(pc->inout_mask, &handle, &offset, &length, &inc);
        pos = offset;

        for (unsigned i = 0; i < n_params && i < length; i++, pos += inc) {
            size_t word_pos = pos / 32;
            size_t mask = 1L << (pos % 32);

            if (bits[word_pos] & mask)
                gig_value_from_scm((GValue *)(params + i), scm_c_value_ref(_ret, idx++));
        }
        scm_array_handle_release(&handle);
    }
}

static SCM
marshal_body(void *data)
{
    struct marshal_args *args = data;
    _gig_closure_marshal_inner(args->closure, args->ret, args->n_params, args->params);
    return SCM_UNSPECIFIED;
}

// A handler's error mustn't unwind through the signal emission, which
// would skip the other handlers and leave GLib's emission state behind:
// it is raised once the call into C returns.
static void *
marshal_in_guile(void *data)
{
    gig_callerr_catch("signal handler", marshal_body, data, NULL);
    return NULL;
}

// A signal may be emitted in a thread that isn't in Guile mode.
static void
_gig_closure_marshal(GClosure *closure, GValue *ret, unsigned n_params, const GValue *params,
                     void *hint, void *marshal_data)
{
    struct marshal_args args = { closure, ret, n_params, params };
    (void)hint;
    (void)marshal_data;
    scm_with_guile(marshal_in_guile, &args);
}

GClosure *
gig_closure_new(SCM callback, SCM inout_mask)
{
    GClosure *closure = g_closure_new_simple(sizeof(GigClosure), NULL);
    GigClosure *gig_closure = (GigClosure *)closure;
    g_closure_add_invalidate_notifier(closure, NULL, _gig_closure_invalidate);
    g_closure_set_marshal(closure, _gig_closure_marshal);
    // FIXME: what about garbage collection?
    gig_closure->callback = scm_gc_protect_object(callback);
    if (SCM_UNBNDP(inout_mask) || scm_is_false(inout_mask))
        gig_closure->inout_mask = SCM_UNDEFINED;
    else
        gig_closure->inout_mask = scm_gc_protect_object(inout_mask);
    return closure;
}

static SCM
invoke_closure(SCM closure, SCM return_type, SCM inout_mask, SCM args)
{
    SCM_ASSERT_TYPE(SCM_IS_A_P(closure, gig_closure_type()), closure, SCM_ARG1, "%invoke-closure",
                    "closure");
    GClosure *real_closure = gig_type_peek_typed_object(closure, gig_closure_type());
    SCM_ASSERT_TYPE(scm_is_list(args), args, SCM_ARG2, "%invoke-closure", "list");

    GType ret_type = scm_to_gtype(return_type);
    if (!G_TYPE_IS_VALUE(ret_type))
        scm_wrong_type_arg_msg("%invoke-closure", SCM_ARG2, return_type, "value GType");

    size_t nargs = scm_c_length(args);
    SCM iter = args;
    for (size_t narg = 0; narg < nargs; narg++, iter = scm_cdr(iter))
        if (!SCM_IS_A_P(scm_car(iter), gig_value_type()))
            scm_wrong_type_arg_msg("%invoke-closure", SCM_ARGn, scm_car(iter), "GValue");

    // Each GValue handed to Scheme below is released on its own with
    // g_boxed_free, so each needs its own allocation.
    GValue *params = g_new0(GValue, nargs);
    GValue *retval = g_new0(GValue, 1);
    SCM ret;

    g_value_init(retval, ret_type);

    iter = args;
    for (size_t narg = 0; narg < nargs; narg++, iter = scm_cdr(iter)) {
        const GValue *arg = gig_type_peek_typed_object(scm_car(iter), gig_value_type());
        g_value_init(params + narg, G_VALUE_TYPE(arg));
        g_value_copy(arg, params + narg);
    }

    g_closure_invoke(real_closure, retval, nargs, params, NULL);
    ret = gig_type_transfer_object(G_TYPE_VALUE, retval, GI_TRANSFER_EVERYTHING);

    if (scm_is_bitvector(inout_mask)) {
        ret = scm_cons(ret, SCM_EOL);

        size_t offset, length;
        ssize_t pos = 0, inc;
        scm_t_array_handle handle;
        const uint32_t *bits;

        size_t bit_count = scm_c_bitvector_count(inout_mask);
        if (bit_count > nargs) {
            for (size_t narg = 0; narg < nargs; narg++)
                g_value_unset(params + narg);
            g_free(params);
            scm_misc_error(NULL, "~S returned fewer values than we should unpack",
                           scm_list_1(closure));
        }

        bits = scm_bitvector_elements(inout_mask, &handle, &offset, &length, &inc);
        pos = offset;

        for (size_t i = 0; i < nargs && i < length; i++, pos += inc) {
            size_t word_pos = pos / 32;
            size_t mask = 1L << (pos % 32);

            if (bits[word_pos] & mask) {
                GValue *out = g_new0(GValue, 1);
                g_value_init(out, G_VALUE_TYPE(params + i));
                g_value_copy(params + i, out);
                ret = scm_cons(gig_type_transfer_object(G_TYPE_VALUE, out,
                                                        GI_TRANSFER_EVERYTHING), ret);
            }
        }
        scm_array_handle_release(&handle);
        ret = scm_values(scm_reverse_x(ret, SCM_EOL));
    }

    for (size_t narg = 0; narg < nargs; narg++)
        g_value_unset(params + narg);
    g_free(params);
    return ret;
}

static SCM
procedure_to_closure(SCM procedure, SCM inout_mask)
{
    SCM_ASSERT_TYPE(scm_is_procedure(procedure), procedure, SCM_ARG1,
                    "procedure->closure", "procedure");
    SCM_ASSERT_TYPE(SCM_UNBNDP(inout_mask) ||
                    scm_is_bitvector(inout_mask), procedure, SCM_ARG2,
                    "procedure->closure", "bitvector");
    GClosure *cls = gig_closure_new(procedure, inout_mask);
    g_closure_ref(cls);
    g_closure_sink(cls);
    return gig_type_transfer_object(G_TYPE_CLOSURE, cls, GI_TRANSFER_EVERYTHING);
}

void
gig_init_closure()
{
    scm_c_define_gsubr("procedure->closure", 1, 1, 0, procedure_to_closure);
    scm_c_define_gsubr("%invoke-closure", 4, 0, 0, invoke_closure);
}
