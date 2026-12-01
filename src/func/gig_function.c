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
#include <assert.h>
#include <string.h>
#include <ffi.h>
#include <stdbool.h>
#include <libguile/hooks.h>
#include "../type.h"
#include "gig_argument.h"
#include "gig_args_store.h"
#include "gig_util_priv.h"
#include "gig_arg_map_priv.h"
#include "gig_function_priv.h"

typedef struct _GigFunction
{
    GIFunctionInfo *function_info;
    ffi_closure *closure;
    ffi_cif cif;
    void *function_ptr;
    char *name;
    ffi_type **atypes;
    GigArgMap *amap;
} GigFunction;

// Never freed: other threads, such as Guile's finalizer thread, can
// call these functions until the process ends.
// Typelibs may be loaded in several threads at once.  A Guile mutex,
// released if making a function raises an error, is held while one is
// looked up and made, so that two threads don't make the same one.
static SCM function_cache_mutex = SCM_BOOL_F;
static keyval_t *function_cache = NULL;

SCM top_type;

SCM sym_self;

#if HAVE_SCM_HOOKS
SCM gig_before_function_hook;
#endif

static GigGsubr *check_gsubr_cache(GICallableInfo *function_info, SCM self_type,
                                   int *required_input_count, int *optional_input_count,
                                   SCM *formals, SCM *specializers);
static GigGsubr *create_gsubr(GIFunctionInfo *function_info, const char *name, SCM self_type,
                              int *required_input_count, int *optional_input_count,
                              SCM *formals, SCM *specializers);
static void make_formals(GICallableInfo *, GigArgMap *, int n_inputs, SCM self_type,
                         SCM *formals, SCM *specializers);
static void function_binding(ffi_cif *cif, void *ret, void **ffi_args, void *user_data);
static SCM function_invoke(GIFunctionInfo *info, GigArgMap *amap, const char *name,
                           GObject *object, SCM s_self, SCM args, GError **error);

static SCM proc4function(GIFunctionInfo *info, const char *name, SCM self_type,
                         int *req, int *opt, SCM *formals, SCM *specs);
static SCM proc4signal(GISignalInfo *info, const char *name, SCM self_type,
                       int *req, int *opt, SCM *formals, SCM *specs);

// Returns a list of GTypes that used by this function call
GType *
gig_function_get_arg_gtypes(GICallableInfo *info, size_t *len)
{
    // FIXME: should reuse this amap
    GigArgMap *amap;
    GType *types;

    amap = gig_amap_new(g_base_info_get_name(info), info);
    *len = 0;
    if (amap == NULL)
        return NULL;
    types = gig_amap_get_gtype_list(amap, len);
    gig_amap_free(amap);
    return types;
}

SCM
gig_function_define(GType type, GICallableInfo *info, const char *_namespace)
{
    scm_dynwind_begin(0);
    SCM def;
    SCM defs = SCM_EOL;
    bool is_method = g_callable_info_is_method(info);

    char *function_name = NULL;
    char *method_name = NULL;
    function_name = scm_dynfree(gig_callable_info_make_name(info, _namespace));

    int required_input_count, optional_input_count;
    SCM formals, specializers, self_type = SCM_UNDEFINED;

    gig_debug_load("%s - bound to %s %s%s%s",
                   function_name,
                   (GI_IS_SIGNAL_INFO(info) ? "signal" : (is_method ? "method" : "function")),
                   (_namespace ? _namespace : ""), (_namespace ? "." : ""),
                   g_base_info_get_name(info));

    if (is_method) {
        // Methods of the plain structs that are foreign objects.
        const GigForeignStruct *fs = NULL;
        if (type == G_TYPE_NONE) {
            GIBaseInfo *container = g_base_info_get_container(info);
            fs = gig_foreign_struct_find(container);
        }
        if (fs != NULL)
            self_type = gig_foreign_struct_scheme_type(fs);
        else
            self_type = gig_type_get_scheme_type(type);
        // Leave through 'end' so that the dynwind context is closed.
        if (scm_is_unknown_class(self_type)) {
            g_critical("%s: no class for %s", function_name, g_type_name(type));
            goto end;
        }
        method_name = scm_dynfree(gig_callable_info_make_name(info, NULL));
        // A shorthand such as begin, for GtkGesture's signal, would
        // replace Guile's syntax in every module that imports it.
        if (scm_is_core_syntax_name(method_name)) {
            gig_debug_load("%s - no shorthand %s, which is Guile syntax", function_name,
                           method_name);
            method_name = NULL;
        }
        else
            gig_debug_load("%s - shorthand for %s", method_name, function_name);
    }

    SCM proc = SCM_UNDEFINED;
    if (GI_IS_FUNCTION_INFO(info))
        proc = proc4function((GIFunctionInfo *)info, function_name, self_type,
                             &required_input_count, &optional_input_count,
                             &formals, &specializers);
    else if (GI_IS_SIGNAL_INFO(info))
        proc = proc4signal((GISignalInfo *)info, function_name, self_type,
                           &required_input_count, &optional_input_count, &formals, &specializers);
    else
        assert_not_reached();

    if (SCM_UNBNDP(proc))
        goto end;

    def =
        scm_define_methods_from_procedure(function_name, proc, optional_input_count, formals,
                                          specializers);
    if (!SCM_UNBNDP(def))
        defs = scm_cons(def, defs);
    if (is_method && method_name != NULL) {
        def =
            scm_define_methods_from_procedure(method_name, proc, optional_input_count, formals,
                                              specializers);
        if (!SCM_UNBNDP(def))
            defs = scm_cons(def, defs);
    }

  end:
    scm_dynwind_end();
    return defs;
}

static SCM
proc4function(GIFunctionInfo *info, const char *name, SCM self_type,
              int *req, int *opt, SCM *formals, SCM *specializers)
{
    scm_dynwind_begin(0);
    scm_dynwind_lock_mutex(function_cache_mutex);
    GigGsubr *func_gsubr = check_gsubr_cache(info, self_type, req, opt,
                                             formals, specializers);
    if (!func_gsubr)
        func_gsubr = create_gsubr(info, name, self_type, req, opt, formals, specializers);
    scm_dynwind_end();

    if (!func_gsubr) {
        gig_debug_load("%s - could not create a gsubr", name);
        return SCM_UNDEFINED;
    }

    return scm_c_make_gsubr(name, 0, 0, 1, func_gsubr);
}

static SCM
proc4signal(GISignalInfo *info, const char *name, SCM self_type, int *req, int *opt, SCM *formals,
            SCM *specializers)
{
    GigArgMap *amap;

    amap = gig_amap_new(name, info);
    if (amap == NULL)
        return SCM_UNDEFINED;

    gig_amap_s_input_count(amap, req, opt);
    (*req)++;

    make_formals(info, amap, *req + *opt, self_type, formals, specializers);

    GigSignalSlot slots[] = { GIG_SIGNAL_SLOT_NAME, GIG_SIGNAL_SLOT_OUTPUT_MASK };
    SCM values[2];

    // use base_info name without transformations, otherwise we could screw things up
    values[0] = scm_from_utf8_string(g_base_info_get_name(info));
    values[1] = scm_c_make_bitvector(*req + *opt, SCM_BOOL_F);

    size_t offset, length;
    gssize pos = 0, inc;
    scm_t_array_handle handle;
    uint32_t *bits = scm_bitvector_writable_elements(values[1], &handle, &offset, &length, &inc);
    pos = offset + inc;

    /* Set up output mask.
     * This does not seem to affect argument handling all that much, but
     * we can probably take some work off the user when it comes to setting up
     * handlers.
     */
    for (int i = 1; i < *req + *opt; i++, pos += inc) {
        size_t word_pos = pos / 32;
        size_t mask = 1L << (pos % 32);
        GigArgMapEntry *entry = gig_amap_get_input_entry_by_s(amap, i - 1);
        if (entry->is_s_output)
            bits[word_pos] |= mask;
    }
    scm_array_handle_release(&handle);
    gig_amap_free(amap);

    SCM signal = gig_make_signal(2, slots, values);

    // check for collisions
    SCM current_definition = scm_current_module_definition(scm_from_utf8_symbol(name));
    if (scm_is_true(current_definition))
        for (SCM iter = scm_generic_function_methods(current_definition);
             scm_is_pair(iter); iter = scm_cdr(iter))
            if (scm_is_equal(*specializers, scm_method_specializers(scm_car(iter)))) {
                // we'd be overriding an already defined generic method, let's not do that
                scm_slot_set_x(signal, scm_from_utf8_symbol("procedure"),
                               scm_method_procedure(scm_car(iter)));
                break;
            }

    return signal;
}

static GigGsubr *
check_gsubr_cache(GICallableInfo *function_info, SCM self_type, int *required_input_count,
                  int *optional_input_count, SCM *formals, SCM *specializers)
{
    // Check the cache to see if this function has already been created.
    GigFunction *gfn = (GigFunction *)keyval_find_entry(function_cache, (uintptr_t) function_info);

    if (gfn == NULL)
        return NULL;

    gig_amap_s_input_count(gfn->amap, required_input_count, optional_input_count);

    if (g_callable_info_is_method(gfn->function_info))
        (*required_input_count)++;

    make_formals(gfn->function_info,
                 gfn->amap,
                 *required_input_count + *optional_input_count, self_type, formals, specializers);

    return gfn->function_ptr;
}

SCM char_type;
SCM list_type;
SCM string_type;

// This computes the specializer for an argument of a method.  Notably
// here are special cases when using the direct GType-to-SCM class
// mapping would give unfortunate results.
static SCM
type_specializer(GigTypeMeta *meta)
{
    if (meta->gtype == G_TYPE_GTYPE)
        // This could either an unsigned integer, or an type class.
        return scm_get_unknown_class();
    else if (meta->gtype == G_TYPE_PRIV_C_ARRAY
             || meta->gtype == G_TYPE_ARRAY
             || meta->gtype == G_TYPE_BYTE_ARRAY || meta->gtype == G_TYPE_PTR_ARRAY)
        // Lots of different ways to represent arrays: bytevectors
        // unicode strings, etc.
        return scm_get_unknown_class();

    switch (meta->gtype) {
    case G_TYPE_POINTER:
        // special case: POINTER can also mean string, list or callback
        switch (meta->pointer_type) {
        case GIG_DATA_UTF8_STRING:
        case GIG_DATA_LOCALE_STRING:
            return string_type;
        case GIG_DATA_LIST:
        case GIG_DATA_SLIST:
            return list_type;
        case GIG_DATA_CALLBACK:
            return scm_get_applicable_class();
        default:
            return scm_get_unknown_class();
        }
    case G_TYPE_CHAR:
    case G_TYPE_UCHAR:
        // These could be character or integers, so don't use them for
        // specialization.
        return scm_get_unknown_class();
    case G_TYPE_ENUM:
    case G_TYPE_FLAGS:
        // An enum or flags type without a GType: a symbol or a list of
        // symbols will do too.
        return scm_get_unknown_class();
    case G_TYPE_UINT:
        // special case: Unicode characters
        if (meta->is_unichar)
            return char_type;
        /* fall through */
    default:
        // Likewise for an enum or flags argument.
        if (G_TYPE_FUNDAMENTAL(meta->gtype) == G_TYPE_ENUM
            || G_TYPE_FUNDAMENTAL(meta->gtype) == G_TYPE_FLAGS)
            return scm_get_unknown_class();
        // usual case: refer to the already existing mapping of GType to scheme type
        return gig_type_get_scheme_type(meta->gtype);
    }
}

static void
make_formals(GICallableInfo *callable,
             GigArgMap *argmap, int n_inputs, SCM self_type, SCM *formals, SCM *specializers)
{
    SCM i_formal, i_specializer;

    i_formal = *formals = scm_make_list(scm_from_int(n_inputs), SCM_BOOL_F);
    i_specializer = *specializers = scm_make_list(scm_from_int(n_inputs), top_type);

    if (g_callable_info_is_method(callable)) {
        scm_set_car_x(i_formal, sym_self);
        scm_set_car_x(i_specializer, self_type);

        i_formal = scm_cdr(i_formal);
        i_specializer = scm_cdr(i_specializer);
        n_inputs--;
    }

    for (int s = 0; s < n_inputs;
         s++, i_formal = scm_cdr(i_formal), i_specializer = scm_cdr(i_specializer)) {
        GigArgMapEntry *entry = gig_amap_get_input_entry_by_s(argmap, s);
        char *formal = scm_dynfree(make_scm_name(entry->name));
        scm_set_car_x(i_formal, scm_from_utf8_symbol(formal));
        // Don't force types on nullable input, as #f can also be used to represent
        // NULL.
        if (entry->meta.is_nullable)
            continue;

        SCM s_type = type_specializer(&entry->meta);
        if (!scm_is_unknown_class(s_type))
            scm_set_car_x(i_specializer, s_type);
    }
}

static GigGsubr *
create_gsubr(GIFunctionInfo *function_info, const char *name, SCM self_type,
             int *required_input_count, int *optional_input_count, SCM *formals, SCM *specializers)
{
    GigFunction *gfn;
    ffi_type *ffi_ret_type;
    GigArgMap *amap;

    amap = gig_amap_new(name, function_info);
    if (amap == NULL) {
        gig_debug_load("%s - invalid argument map", name);
        return NULL;
    }

    gfn = xcalloc(1, sizeof(GigFunction));
    gfn->function_info = function_info;
    gfn->amap = amap;
    free(gfn->name);
    gfn->name = xstrdup(name);
    g_base_info_ref(function_info);

    gig_amap_s_input_count(gfn->amap, required_input_count, optional_input_count);

    if (g_callable_info_is_method(gfn->function_info))
        (*required_input_count)++;

    make_formals(gfn->function_info, gfn->amap, *required_input_count + *optional_input_count,
                 self_type, formals, specializers);

    // STEP 1
    // Allocate the block of memory that FFI uses to hold a closure
    // object, and set a pointer to the corresponding executable
    // address.
    gfn->closure = ffi_closure_alloc(sizeof(ffi_closure), &(gfn->function_ptr));

    g_return_val_if_fail(gfn->closure != NULL, NULL);
    g_return_val_if_fail(gfn->function_ptr != NULL, NULL);

    // STEP 2
    // Next, we begin to construct an FFI_CIF to describe the function
    // call.

    // Initialize the argument info vectors.
    int have_args = 0;
    if (*required_input_count + *optional_input_count > 0) {
        gfn->atypes = xcalloc(1, sizeof(ffi_type *));
        gfn->atypes[0] = &ffi_type_pointer;
        have_args = 1;
    }
    else
        gfn->atypes = NULL;

    // The return type is also SCM, for which we use a pointer.
    ffi_ret_type = &ffi_type_pointer;

    // Initialize the CIF Call Interface Struct.
    ffi_status prep_ok;
    prep_ok = ffi_prep_cif(&(gfn->cif), FFI_DEFAULT_ABI, have_args, ffi_ret_type, gfn->atypes);

    if (prep_ok != FFI_OK)
        scm_misc_error("gir-function-create-gsubr",
                       "closure call interface preparation error #~A",
                       scm_list_1(scm_from_int(prep_ok)));

    // STEP 3
    // Initialize the closure
    ffi_status closure_ok;
    closure_ok = ffi_prep_closure_loc(gfn->closure, &(gfn->cif), function_binding, gfn,
                                      gfn->function_ptr);

    if (closure_ok != FFI_OK)
        scm_misc_error("gir-function-create-gsubr",
                       "closure location preparation error #~A",
                       scm_list_1(scm_from_int(closure_ok)));

    keyval_add_entry(function_cache, (uintptr_t) function_info, (uintptr_t) gfn);

    return gfn->function_ptr;
}

static SCM
function_invoke(GIFunctionInfo *func_info, GigArgMap *amap, const char *name, GObject *self,
                SCM s_self, SCM args, GError **error)
{
    GigArgsStore *store;
    gboolean ok;

    // Converting the arguments or the results can raise a Scheme
    // error; free the store (and the temporaries it holds) either way.
    scm_dynwind_begin(0);
    store = gig_args_store_new(amap->c_input_len, amap->c_output_len);
    scm_dynwind_unwind_handler((void (*)(void *))gig_args_store_free, store,
                               SCM_F_WIND_EXPLICITLY);
    gig_args_store_initialize(store, amap, name, self, args);
    // A method that takes its instance with transfer full, such as
    // g_bytes_unref_to_array, consumes a reference: give it its own,
    // once the arguments are converted, so that an error doesn't leak
    // it.  The wrapper keeps its own.
    if (scm_is_true(s_self)
        && g_callable_info_get_instance_ownership_transfer(func_info) == GI_TRANSFER_EVERYTHING)
        store->in_args[0].v_pointer = gig_type_ref_object(s_self);

    // Make the actual call.
    // Use GObject's ffi to call the C function.
    if (self != NULL)
        gig_debug("%s - calling with self plus %d input and %d output arguments",
                  name, amap->c_input_len, amap->c_output_len);
    else
        gig_debug("%s - calling with %d input and %d output arguments",
                  name, amap->c_input_len, amap->c_output_len);
    gig_amap_dump(name, amap);

    GIArgument return_arg;
    return_arg.v_pointer = NULL;
    // An error raised by Scheme code that C calls back is raised here,
    // once C has returned.
    SCM callerr = gig_callerr_begin();
    gig_args_store_mark_invoked(store);
    ok = g_function_info_invoke(func_info, store->in_args,
                                amap->c_input_len + (self ? 1 : 0),
                                store->out_args, amap->c_output_len, &return_arg, error);
    gig_callerr_end(callerr);
    SCM ret = gig_args_store_return_value(store, amap, name, self, args, ok, &return_arg);

    scm_dynwind_end();

    return ret;
}

SCM
gig_callable_invoke(GICallableInfo *callable_info, void *callable, GigArgMap *amap,
                    const char *name, GObject *self, SCM args, GError **error)
{
    GigArgsStore *store;
    gboolean ok;
    GIArgument return_arg;

    // Free the store even if a conversion raises a Scheme error.
    scm_dynwind_begin(0);
    store = gig_args_store_new(amap->c_input_len, amap->c_output_len);
    scm_dynwind_unwind_handler((void (*)(void *))gig_args_store_free, store,
                               SCM_F_WIND_EXPLICITLY);
    gig_args_store_initialize(store, amap, name, self, args);

    // Make the actual call.
    // Use GObject's ffi to call the C function.
    if (self != NULL)
        gig_debug("%s - calling with self plus %d input and %d output arguments",
                  name, amap->c_input_len, amap->c_output_len);
    else
        gig_debug("%s - calling with %d input and %d output arguments",
                  name, amap->c_input_len, amap->c_output_len);
    gig_amap_dump(name, amap);

    SCM callerr = gig_callerr_begin();
    gig_args_store_mark_invoked(store);
    ok = g_callable_info_invoke(callable_info, callable,
                                store->in_args,
                                amap->c_input_len + (self != NULL ? 1 : 0),
                                store->out_args,
                                amap->c_output_len, &return_arg,
                                g_callable_info_is_method(callable_info),
                                g_callable_info_can_throw_gerror(callable_info), error);
    gig_callerr_end(callerr);

    SCM ret = gig_args_store_return_value(store, amap, name, self, args, ok, &return_arg);

    scm_dynwind_end();

    return ret;
}


// This is the core of a dynamically generated GICallable function wrapper.
// It converts FFI arguments to SCM arguments, converts those
// SCM arguments into GIArguments, calls the C function,
// and returns the results as an SCM packed into an FFI argument.
// Also, it converts GErrors into SCM misc-errors.
static void
function_binding(ffi_cif *cif, void *ret, void **ffi_args, void *user_data)
{
    GigFunction *gfn = user_data;
    GObject *self = NULL;
    SCM s_args = SCM_UNDEFINED;

    // Scheme calls this, so the thread is in Guile mode.  (scm_init_guile
    // would find the stack's bounds, reading /proc/self/maps for the
    // main thread, on every call.)

    assert(cif != NULL);
    assert(ret != NULL);
    assert(ffi_args != NULL);
    assert(user_data != NULL);

    unsigned n_args = cif->nargs;

    // we have either 0 args or 1 args, which is the already packed list
    assert(n_args <= 1);

    if (n_args)
        s_args = SCM_PACK(*(scm_t_bits *) (ffi_args[0]));

    if (SCM_UNBNDP(s_args))
        s_args = SCM_EOL;

#if HAVE_SCM_HOOKS
    if (!scm_is_empty_hook(gig_before_function_hook))
        scm_c_activate_hook_2(gig_before_function_hook, scm_from_utf8_string(gfn->name), s_args);
#endif

    // The wrapper of the instance, if it is one.
    SCM s_self = SCM_BOOL_F;
    if (g_callable_info_is_method(gfn->function_info)) {
        // The method's specializer has checked its type.
        self = gig_foreign_struct_peek_any(scm_car(s_args));
        if (self == NULL) {
            s_self = scm_car(s_args);
            self = gig_type_peek_object(s_self);
        }
        s_args = scm_cdr(s_args);
    }

    // Then invoke the actual function
    GError *err = NULL;
    SCM output = function_invoke(gfn->function_info, gfn->amap, gfn->name, self, s_self, s_args,
                                 &err);

    // If there is a GError, write an error and exit.
    if (err)
        gig_gerror_raise(gfn->name, err);

    *(ffi_arg *)ret = SCM_UNPACK(output);
}

void
gig_init_function(void)
{
    function_cache = keyval_new();
    function_cache_mutex = scm_permanent_object(scm_make_recursive_mutex());

    top_type = scm_get_top_class();
    char_type = scm_get_char_class();
    list_type = scm_get_list_class();
    string_type = scm_get_string_class();

    sym_self = scm_from_utf8_symbol("self");

#if HAVE_SCM_HOOKS
    gig_before_function_hook = scm_permanent_object(scm_make_hook(scm_from_size_t(2)));
    scm_c_define("%before-function-hook", gig_before_function_hook);
#endif
}
