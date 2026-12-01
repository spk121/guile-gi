// Copyright (C) 2018, 2019, 2020, 2022 Michael L. Gran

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
#include "gig_object_priv.h"
#include "gig_type_priv.h"
#include "gig_signal_priv.h"
#include "gig_closure.h"
#include "gig_value.h"
#include "gig_foreign_struct.h"

GQuark gig_user_object_properties;

typedef struct _GigUserObjectInitInfo
{
    GType type;
    size_t n_properties;
    GParamSpec **properties;
    size_t n_signals;
    GigSignalSpec **signals;
    // The interfaces the type adds.
    size_t n_interfaces;
    GType *interfaces;
    // Virtual function overrides: closures to store at OFFSET in the
    // class or interface struct of STRUCT_TYPE.
    size_t n_overrides;
    struct
    {
        GType struct_type;
        size_t offset;
        void *func;
    } *overrides;
    // A procedure called with the class once it is set up, or #f.
    SCM class_init;
} GigUserObjectInitInfo;

static SCM
gig_object_take(GObject *object)
{
    return gig_type_transfer_object(G_OBJECT_TYPE(object), object, GI_TRANSFER_EVERYTHING);
}


static SCM
gig_object_ref(GObject *object)
{
    return gig_type_transfer_object(G_OBJECT_TYPE(object), object, GI_TRANSFER_NOTHING);
}

static GObject *
gig_object_peek(SCM object)
{
    return gig_type_peek_typed_object(object, gig_object_type());
}

static GParamSpec *
gig_paramspec_peek(SCM object)
{
    return gig_type_peek_typed_object(object, gig_paramspec_type());
}

typedef struct
{
    size_t n;
    GValue *values;
} GigValueArray;

static void
unset_value_array(void *data)
{
    GigValueArray *arr = data;
    for (size_t i = 0; i < arr->n; i++)
        if (G_IS_VALUE(&arr->values[i]))
            g_value_unset(&arr->values[i]);
}

// A unichar property, which is read as a character, can be set with one.
static bool
set_unichar_property_value(GParamSpec *pspec, GValue *value, SCM svalue)
{
    if (!G_IS_PARAM_SPEC_UNICHAR(pspec) || !SCM_CHARP(svalue))
        return false;
    g_value_set_uint(value, SCM_CHAR(svalue));
    return true;
}

// Whether VALUE is one that PSPEC allows.  GLib only warns about
// setting a property to one it doesn't, and leaves the property be.
static bool
is_valid_property_value(GParamSpec *pspec, const GValue *value)
{
    if (pspec->flags & G_PARAM_LAX_VALIDATION)
        return true;
    GValue copy = G_VALUE_INIT;
    g_value_init(&copy, G_VALUE_TYPE(value));
    g_value_copy(value, &copy);
    // Validating changes an invalid value into a valid one.
    bool valid = !g_param_value_validate(pspec, &copy);
    g_value_unset(&copy);
    return valid;
}

static SCM
gig_i_scm_make_gobject(SCM s_gtype, SCM s_prop_keylist)
{
#define FUNC "%make-gobject"
    GType type;
    GObject *obj;
    GObjectClass *_class;
    size_t n_prop;
    const char **keys;
    GValue *values;
    GigValueArray value_array = { 0, NULL };

    type = scm_to_gtype(s_gtype);

    SCM_ASSERT_TYPE(G_TYPE_IS_CLASSED(type), s_gtype, SCM_ARG1, FUNC,
                    "typeid derived from G_TYPE_OBJECT or scheme type derived from <GObject>");
    // GLib aborts the process for these.
    if (!G_TYPE_IS_OBJECT(type) || !G_TYPE_IS_INSTANTIATABLE(type))
        scm_wrong_type_arg_msg(FUNC, SCM_ARG1, s_gtype, "class of objects");
    if (G_TYPE_IS_ABSTRACT(type))
        scm_misc_error(FUNC, "can't make an instance of the abstract class ~A",
                       scm_list_1(gig_type_get_scheme_type(type)));

    if (scm_is_unknown_class(gig_type_get_scheme_type(type)))
        scm_misc_error(FUNC, "type ~S lacks introspection", scm_list_1(s_gtype));

    scm_dynwind_begin(0);

    if (scm_is_list(s_prop_keylist) && (scm_c_length(s_prop_keylist) != 0)) {
        // This may set the class up, calling its class-init procedure:
        // raise any error in it, once the class is released on unwinding.
        SCM class_callerr = gig_callerr_begin();
        _class = g_type_class_ref(type);
        scm_dynwind_unwind_handler(g_type_class_unref, _class, SCM_F_WIND_EXPLICITLY);
        gig_callerr_end(class_callerr);

        n_prop = scm_c_length(s_prop_keylist) / 2;
        keys = scm_dynfree(calloc(n_prop, sizeof(char *)));
        values = scm_dynfree(calloc(n_prop, sizeof(GValue)));
        value_array.n = n_prop;
        value_array.values = values;
        // Registered after scm_dynfree, so it runs before VALUES is freed.
        scm_dynwind_unwind_handler(unset_value_array, &value_array, SCM_F_WIND_EXPLICITLY);

        SCM iter = s_prop_keylist;
        for (size_t i = 0; i < n_prop; i++, iter = scm_cddr(iter)) {
            SCM key = scm_car(iter);
            SCM s_value = scm_cadr(iter);

            SCM_ASSERT_TYPE(scm_is_keyword(key), key, SCM_ARGn, FUNC, "keyword");

            key = scm_keyword_to_string(key);

            keys[i] = scm_dynfree(scm_to_utf8_string(key));
            GParamSpec *pspec = g_object_class_find_property(_class, keys[i]);
            if (!pspec) {
                scm_misc_error(FUNC, "unknown object parameter ~S", scm_list_1(key));
            }
            // GLib only warns.
            else if (!(pspec->flags & G_PARAM_WRITABLE)) {
                scm_misc_error(FUNC, "property ~A is not writable", scm_list_1(key));
            }
            else {
                GValue *value = &values[i];
                g_value_init(value, G_PARAM_SPEC_VALUE_TYPE(pspec));
                if (!set_unichar_property_value(pspec, value, s_value)
                    && gig_value_from_scm(value, s_value))
                    scm_misc_error(FUNC, "unable to convert parameter ~S", scm_list_1(s_value));
                if (!is_valid_property_value(pspec, value))
                    scm_misc_error(FUNC, "~S is not a valid value of ~A",
                                   scm_list_2(s_value, key));
            }
        }
    }
    else {
        n_prop = 0;
        keys = NULL;
        values = NULL;
    }

    // Errors in signal handlers and virtual functions that this calls
    // are raised once it returns.
    SCM callerr = gig_callerr_begin();
    obj = g_object_new_with_properties(type, n_prop, keys, values);
    scm_dynwind_end();

    assert(obj);

    // Raise any such error once the object is ours, so it isn't leaked.
    SCM result = gig_object_take(obj);
    gig_callerr_end(callerr);
    return result;
#undef FUNC
}

static GParamSpec *
get_paramspec(const GObject *self, const char *prop)
{
    GObjectClass *oclass = G_OBJECT_GET_CLASS(self);
    return g_object_class_find_property(oclass, prop);
}

// OBJ's property for PSPEC: PSPEC itself, or the property that OBJ's
// class defines in place of an interface's or an ancestor's property
// of the same name.  NULL if OBJ has neither.
static GParamSpec *
object_pspec(GObject *obj, GParamSpec *pspec)
{
    if (pspec == NULL)
        return NULL;
    GParamSpec *found = get_paramspec(obj, pspec->name);
    if (found == pspec)
        return found;
    if (found != NULL && g_type_is_a(G_OBJECT_TYPE(obj), pspec->owner_type))
        return found;
    return NULL;
}

static SCM
gig_i_scm_get_pspec(SCM self, SCM prop)
{
    GObject *obj;
    char *name;
    GParamSpec *pspec;

    SCM_ASSERT(SCM_IS_A_P(self, gig_object_type()), self, SCM_ARG1, "%get-pspec");

    scm_dynwind_begin(0);
    obj = gig_object_peek(self);
    name = scm_dynfree(scm_to_utf8_string(prop));
    pspec = get_paramspec(obj, name);
    if (!pspec) {
        scm_misc_error("%get-pspec",
                       "object of type ~A does not have a property ~S",
                       scm_list_2(SCM_CLASS_OF(self), prop));
    }
    scm_dynwind_end();

    return gig_type_transfer_object(G_PARAM_SPEC_TYPE(pspec), pspec, GI_TRANSFER_NOTHING);
}

static SCM
gig_i_scm_get_property(SCM self, SCM property)
{
    SCM ret;

    GParamSpec *pspec;
    GObject *obj;

    GValue value = { 0, };

    SCM_ASSERT(SCM_IS_A_P(self, gig_object_type()), self, SCM_ARG1, "%get-property");
    SCM_ASSERT(SCM_IS_A_P(property, gig_paramspec_type()), property, SCM_ARG2, "%get-property");
    obj = gig_object_peek(self);
    pspec = object_pspec(obj, gig_paramspec_peek(property));
    if (!pspec) {
        scm_misc_error("%get-property",
                       "object of type ~A does not have a property ~A",
                       scm_list_2(SCM_CLASS_OF(self), property));
    }
    if (!(pspec->flags & G_PARAM_READABLE)) {
        scm_misc_error("%get-property", "property ~A is not readable", scm_list_1(property));
    }

    g_value_init(&value, G_PARAM_SPEC_VALUE_TYPE(pspec));
    g_object_get_property(obj, pspec->name, &value);
    ret = gig_value_param_as_scm(&value, TRUE, pspec);
    g_value_unset(&value);

    return ret;
}

// (set-properties! object #:name value ...): sets several properties,
// as g_object_set does.  Every value is checked and converted first,
// so that an error sets none; the notifications are sent together once
// all are set.
static SCM
gig_i_scm_set_properties_x(SCM self, SCM rest)
{
#define FUNC "set-properties!"
    SCM_ASSERT(SCM_IS_A_P(self, gig_object_type()), self, SCM_ARG1, FUNC);
    GObject *obj = gig_object_peek(self);
    size_t n = scm_c_length(rest);
    if (n % 2 != 0)
        scm_misc_error(FUNC, "expected keywords and values, got ~S", scm_list_1(rest));
    n /= 2;

    scm_dynwind_begin(0);
    const char **names = scm_dynfree(calloc(n, sizeof(char *)));
    GValue *values = scm_dynfree(calloc(n, sizeof(GValue)));
    GigValueArray value_array = { n, values };
    // Registered after scm_dynfree, so it runs before VALUES is freed.
    scm_dynwind_unwind_handler(unset_value_array, &value_array, SCM_F_WIND_EXPLICITLY);

    SCM iter = rest;
    for (size_t i = 0; i < n; i++, iter = scm_cddr(iter)) {
        SCM key = scm_car(iter);
        SCM svalue = scm_cadr(iter);
        SCM_ASSERT_TYPE(scm_is_keyword(key), key, SCM_ARGn, FUNC, "keyword");
        SCM name = scm_keyword_to_string(key);
        names[i] = scm_dynfree(scm_to_utf8_string(name));
        GParamSpec *pspec = g_object_class_find_property(G_OBJECT_GET_CLASS(obj), names[i]);
        if (pspec == NULL)
            scm_misc_error(FUNC, "object of type ~A does not have a property ~A",
                           scm_list_2(SCM_CLASS_OF(self), name));
        if (!(pspec->flags & G_PARAM_WRITABLE))
            scm_misc_error(FUNC, "property ~A is not writable", scm_list_1(name));
        if (pspec->flags & G_PARAM_CONSTRUCT_ONLY)
            scm_misc_error(FUNC, "property ~A can only be set when the object is made",
                           scm_list_1(name));
        g_value_init(&values[i], G_PARAM_SPEC_VALUE_TYPE(pspec));
        if (!set_unichar_property_value(pspec, &values[i], svalue))
            gig_value_from_scm_with_error(&values[i], svalue, FUNC, SCM_ARGn);
        if (!is_valid_property_value(pspec, &values[i]))
            scm_out_of_range(FUNC, svalue);
    }

    SCM callerr = gig_callerr_begin();
    g_object_freeze_notify(obj);
    for (size_t i = 0; i < n; i++)
        g_object_set_property(obj, names[i], &values[i]);
    g_object_thaw_notify(obj);
    scm_dynwind_end();
    gig_callerr_end(callerr);
    return SCM_UNSPECIFIED;
#undef FUNC
}

static SCM
gig_i_scm_set_property_x(SCM self, SCM property, SCM svalue)
{
    GParamSpec *pspec;
    GObject *obj;

    GValue value = { 0, };

    SCM_ASSERT(SCM_IS_A_P(self, gig_object_type()), self, SCM_ARG1, "%set-property!");
    SCM_ASSERT(SCM_IS_A_P(property, gig_paramspec_type()), property, SCM_ARG2, "%set-property");

    obj = gig_object_peek(self);
    pspec = object_pspec(obj, gig_paramspec_peek(property));
    if (!pspec) {
        scm_misc_error("%set-property!",
                       "object of type ~A does not have a property ~A",
                       scm_list_2(SCM_CLASS_OF(self), property));
    }
    if (!(pspec->flags & G_PARAM_WRITABLE)) {
        scm_misc_error("%set-property!", "property ~A is not writable", scm_list_1(property));
    }
    // GLib only warns.
    if (pspec->flags & G_PARAM_CONSTRUCT_ONLY)
        scm_misc_error("%set-property!", "property ~A can only be set when the object is made",
                       scm_list_1(property));

    g_value_init(&value, G_PARAM_SPEC_VALUE_TYPE(pspec));
    if (!set_unichar_property_value(pspec, &value, svalue))
        gig_value_from_scm_with_error(&value, svalue, "%set-property!", SCM_ARG3);
    if (!is_valid_property_value(pspec, &value)) {
        g_value_unset(&value);
        scm_out_of_range("%set-property!", svalue);
    }
    SCM callerr = gig_callerr_begin();
    g_object_set_property(obj, pspec->name, &value);
    g_value_unset(&value);
    gig_callerr_end(callerr);

    return SCM_UNSPECIFIED;
}

static void
make_new_signal(GigSignalSpec *signal_spec, void *user_data)
{
    GType instance_type = GPOINTER_TO_SIZE(user_data);
    g_signal_newv(signal_spec->signal_name, instance_type, signal_spec->signal_flags, NULL,     /* closure */
                  signal_spec->accumulator,
                  signal_spec->accu_data,
                  NULL, signal_spec->return_type, signal_spec->n_params, signal_spec->param_types);
}

// Each instance of a user-defined type stores the values of all of
// its class's properties, along with the GParamSpec each value
// belongs to.  Values are found by GParamSpec, not property id:
// property ids are only unique within the class that installed
// them, and g_object_class_list_properties lists inherited
// properties first, so an id is not an index into this array.
typedef struct
{
    unsigned n;
    GParamSpec **pspecs;
    GValue *values;
} GigUserObjectProperties;

static void
gig_user_object_properties_free(void *data)
{
    GigUserObjectProperties *props = data;
    for (unsigned i = 0; i < props->n; i++)
        if (G_IS_VALUE(&props->values[i]))
            g_value_unset(&props->values[i]);
    g_free(props->values);
    g_free(props->pspecs);
    g_free(props);
}

static GValue *
gig_user_object_find_property(GObject *object, GParamSpec *pspec)
{
    GigUserObjectProperties *props = g_object_get_qdata(object, gig_user_object_properties);
    if (props == NULL)
        return NULL;
    // GObject passes an interface's property that the class overrides
    // as the interface's GParamSpec.
    for (unsigned i = 0; i < props->n; i++)
        if (props->pspecs[i] == pspec || g_param_spec_get_redirect_target(props->pspecs[i]) == pspec)
            return &props->values[i];
    return NULL;
}

static void
gig_user_object_get_property(GObject *object, unsigned property_id, GValue *value,
                             GParamSpec *pspec)
{
    GValue *property = gig_user_object_find_property(object, pspec);
    if (property == NULL) {
        G_OBJECT_WARN_INVALID_PROPERTY_ID(object, property_id, pspec);
        return;
    }
    g_value_copy(property, value);
}

static void
gig_user_object_set_property(GObject *object, unsigned property_id,
                             const GValue *value, GParamSpec *pspec)
{
    GValue *property = gig_user_object_find_property(object, pspec);
    if (property == NULL) {
        G_OBJECT_WARN_INVALID_PROPERTY_ID(object, property_id, pspec);
        return;
    }
    g_param_value_convert(pspec, value, property, FALSE);
}

// The class struct CLASS of a user-defined type, as the class struct
// of its nearest ancestor that guile-gi wraps, such as a
// <GtkWidgetClass>, or otherwise as a foreign pointer.
static SCM
class_struct_to_scm(GObjectClass *_class)
{
    for (GType t = G_TYPE_FROM_CLASS(_class); t != 0; t = g_type_parent(t)) {
        GIBaseInfo *info = g_irepository_find_by_gtype(NULL, t);
        if (info == NULL)
            continue;
        GIStructInfo *struct_info = NULL;
        if (GI_IS_OBJECT_INFO(info))
            struct_info = g_object_info_get_class_struct(info);
        g_base_info_unref(info);
        if (struct_info == NULL)
            continue;
        const GigForeignStruct *fs = gig_foreign_struct_find(struct_info);
        g_base_info_unref(struct_info);
        if (fs != NULL && gig_foreign_struct_is_opaque(fs))
            return gig_foreign_struct_to_scm(fs, _class);
    }
    return scm_from_pointer(_class, NULL);
}

typedef struct
{
    SCM proc;
    GObjectClass *_class;
} ClassInitCall;

static SCM
call_class_init_body(void *data)
{
    ClassInitCall *call = data;
    return scm_call_1(call->proc, class_struct_to_scm(call->_class));
}

// Errors are reported, and raised by the call that made the class, such
// as a make; GLib's class init can't be unwound.
static void *
call_class_init(void *data)
{
    gig_callerr_catch("a class-init procedure", call_class_init_body, data, NULL);
    return NULL;
}

static void
gig_user_class_init(GObjectClass *_class, void *class_info)
{
    GType type = G_TYPE_FROM_CLASS(_class);
    GigUserObjectInitInfo *init_info = class_info;

    // dispose and finalize are inherited from the parent class.
    _class->set_property = gig_user_object_set_property;
    _class->get_property = gig_user_object_get_property;

    /* Since the parent type could be anything, some pointer math is
     * required to figure out where our part of the object class is
     * located. */
    for (size_t i = 0; i < init_info->n_signals; i++)
        make_new_signal(init_info->signals[i], GSIZE_TO_POINTER(type));

    for (size_t i = 0; i < init_info->n_properties; i++)
        g_object_class_install_property(_class, i + 1, init_info->properties[i]);

    // A class must have the properties of the interfaces it implements.
    // Those it doesn't define itself are stored like its own.
    unsigned id = init_info->n_properties + 1;
    for (size_t i = 0; i < init_info->n_interfaces; i++) {
        void *iface = g_type_default_interface_ref(init_info->interfaces[i]);
        unsigned n;
        GParamSpec **pspecs = g_object_interface_list_properties(iface, &n);
        for (unsigned j = 0; j < n; j++)
            if (g_object_class_find_property(_class, pspecs[j]->name) == NULL)
                g_object_class_override_property(_class, id++, pspecs[j]->name);
        g_free(pspecs);
        g_type_default_interface_unref(iface);
    }

    // Overrides of the virtual functions of the class and its
    // ancestors.  Subclasses inherit them with the rest of the class.
    for (size_t i = 0; i < init_info->n_overrides; i++)
        if (!G_TYPE_IS_INTERFACE(init_info->overrides[i].struct_type))
            *(void **)((char *)_class + init_info->overrides[i].offset) =
                init_info->overrides[i].func;

    if (scm_is_true(init_info->class_init)) {
        ClassInitCall call = { init_info->class_init, _class };
        scm_with_guile(call_class_init, &call);
    }
}

static void
gig_user_interface_init(void *g_iface, void *data)
{
    GigUserObjectInitInfo *init_info = data;
    GType iface_type = G_TYPE_FROM_INTERFACE(g_iface);
    for (size_t i = 0; i < init_info->n_overrides; i++)
        if (init_info->overrides[i].struct_type == iface_type)
            *(void **)((char *)g_iface + init_info->overrides[i].offset) =
                init_info->overrides[i].func;
}

static void
gig_user_object_init(GTypeInstance *instance, void *class_ptr)
{
    // instance_init runs once for each user-defined level of the
    // type hierarchy, but CLASS_PTR is always the most-derived class,
    // which already lists every property.  Only set up storage once.
    if (g_object_get_qdata(G_OBJECT(instance), gig_user_object_properties) != NULL)
        return;

    GigUserObjectProperties *props = g_new0(GigUserObjectProperties, 1);
    props->pspecs = g_object_class_list_properties(class_ptr, &props->n);
    props->values = g_new0(GValue, props->n);

    for (unsigned i = 0; i < props->n; i++) {
        const GValue *_default = g_param_spec_get_default_value(props->pspecs[i]);
        g_value_init(props->values + i, props->pspecs[i]->value_type);
        g_value_copy(_default, props->values + i);
    }

    g_object_set_qdata_full(G_OBJECT(instance), gig_user_object_properties, props,
                            gig_user_object_properties_free);
}

static GType
gig_user_object_define(const char *type_name,
                       GType parent_type, size_t n_properties, GParamSpec **properties,
                       size_t n_signals, GigSignalSpec **signals,
                       size_t n_interfaces, GType *interfaces, SCM overrides,
                       SCM class_init)
{
    GTypeInfo type_info;
    GigUserObjectInitInfo *class_init_info;
    GTypeQuery query;
    GType new_type;

    memset(&type_info, 0, sizeof(type_info));

    /* This data will needed when the class is dynamically instantiated. */
    class_init_info = xcalloc(1, sizeof(GigUserObjectInitInfo));
    class_init_info->n_properties = n_properties;
    class_init_info->properties = properties;
    class_init_info->n_signals = n_signals;
    class_init_info->signals = signals;
    class_init_info->n_interfaces = n_interfaces;
    class_init_info->interfaces = xmemdup(interfaces, (n_interfaces + 1) * sizeof(GType));
    class_init_info->n_overrides = scm_c_length(overrides);
    class_init_info->overrides = xcalloc(class_init_info->n_overrides + 1,
                                         sizeof(*class_init_info->overrides));
    for (size_t i = 0; i < class_init_info->n_overrides; i++, overrides = scm_cdr(overrides)) {
        SCM o = scm_car(overrides);
        class_init_info->overrides[i].struct_type = scm_to_gtype(scm_car(o));
        class_init_info->overrides[i].offset = scm_to_size_t(scm_cadr(o));
        class_init_info->overrides[i].func = scm_to_pointer(scm_cddr(o));
    }

    // Kept for as long as the type: forever.
    class_init_info->class_init = scm_permanent_object(class_init);
    type_info.class_data = class_init_info;

    /* Register it. */
    g_type_query(parent_type, &query);
    type_info.class_size = query.class_size;
    type_info.instance_size = query.instance_size;
    type_info.class_init = (GClassInitFunc) gig_user_class_init;
    type_info.instance_init = gig_user_object_init;
    new_type = g_type_register_static(parent_type, type_name, &type_info, 0);
    class_init_info->type = new_type;

    GInterfaceInfo iface_info = { gig_user_interface_init, NULL, class_init_info };
    for (size_t i = 0; i < n_interfaces; i++)
        g_type_add_interface_static(new_type, interfaces[i], &iface_info);

    // An override of a virtual function of an interface that the parent
    // implements: the new type implements the interface again, starting
    // from the parent's implementation, which GLib copies.
    for (size_t i = 0; i < class_init_info->n_overrides; i++) {
        GType iface = class_init_info->overrides[i].struct_type;
        bool added = !G_TYPE_IS_INTERFACE(iface);
        for (size_t j = 0; j < n_interfaces && !added; j++)
            added = (interfaces[j] == iface);
        for (size_t j = 0; j < i && !added; j++)
            added = (class_init_info->overrides[j].struct_type == iface);
        if (!added)
            g_type_add_interface_static(new_type, iface, &iface_info);
    }

    return new_type;
}

static bool is_valid_type_name(const char *name);

static SCM
gig_i_scm_define_type(SCM s_type_name, SCM s_parent_type, SCM s_properties, SCM s_signals,
                      SCM s_interfaces, SCM s_overrides, SCM s_class_init)
{
    char *type_name;
    GType parent_type;
    GType new_type;
    size_t n_properties = 0, n_signals = 0;
    GParamSpec **properties = NULL;
    GigSignalSpec **signals = NULL;

    SCM_ASSERT(scm_is_string(s_type_name), s_type_name, SCM_ARG1, "%define-type");
    SCM_ASSERT(SCM_SUBCLASSP(s_parent_type, gig_object_type()), s_parent_type, SCM_ARG2,
               "%define-type");

    type_name = scm_to_utf8_string(s_type_name);
    bool valid = is_valid_type_name(type_name);
    bool exists = valid && g_type_from_name(type_name) != 0;
    if (!valid || exists) {
        free(type_name);
        scm_misc_error("%define-type",
                       exists ? "a type named ~S already exists"
                       : "~S is not a valid type name: it needs at least three letters, digits "
                       "or characters -_+, and must start with a letter or _",
                       scm_list_1(s_type_name));
    }

    parent_type = scm_to_gtype(s_parent_type);

    if (scm_is_unknown_class(s_parent_type))
        scm_misc_error("%define-type", "type ~S is dupe", scm_list_1(s_parent_type));

    SCM_UNBND_TO_BOOL_F(s_properties);
    SCM_UNBND_TO_BOOL_F(s_signals);
    if (SCM_UNBNDP(s_interfaces) || scm_is_false(s_interfaces))
        s_interfaces = SCM_EOL;
    if (SCM_UNBNDP(s_overrides) || scm_is_false(s_overrides))
        s_overrides = SCM_EOL;
    SCM_ASSERT_TYPE(scm_is_list(s_interfaces), s_interfaces, SCM_ARG5, "%define-type",
                    "list of interface types");
    SCM_ASSERT_TYPE(scm_is_list(s_overrides), s_overrides, SCM_ARG6, "%define-type",
                    "list of virtual function overrides");
    SCM_UNBND_TO_BOOL_F(s_class_init);
    SCM_ASSERT_TYPE(scm_is_false(s_class_init) || scm_is_true(scm_procedure_p(s_class_init)),
                    s_class_init, SCM_ARG7, "%define-type", "procedure or #f");

    // Check the interfaces before registering anything: GLib only
    // warns about these.
    size_t n_interfaces = scm_c_length(s_interfaces);
    GType *interfaces = xcalloc(n_interfaces + 1, sizeof(GType));
    scm_dynwind_begin(0);
    // Freed here only if a check fails.
    scm_dynwind_unwind_handler(free, interfaces, 0);
    {
        SCM iter = s_interfaces;
        for (size_t i = 0; i < n_interfaces; i++, iter = scm_cdr(iter)) {
            GType iface = scm_to_gtype_full(scm_car(iter), "%define-type", SCM_ARG5);
            if (!G_TYPE_IS_INTERFACE(iface))
                scm_misc_error("%define-type", "~S is not an interface", scm_list_1(scm_car(iter)));
            if (g_type_is_a(parent_type, iface))
                scm_misc_error("%define-type", "the parent type already implements ~S",
                               scm_list_1(scm_car(iter)));
            interfaces[i] = iface;
        }
        for (size_t i = 0; i < n_interfaces; i++) {
            unsigned n_prereqs;
            GType *prereqs = g_type_interface_prerequisites(interfaces[i], &n_prereqs);
            for (unsigned k = 0; k < n_prereqs; k++) {
                bool ok = g_type_is_a(parent_type, prereqs[k]);
                for (size_t j = 0; !ok && j < n_interfaces; j++)
                    ok = g_type_is_a(interfaces[j], prereqs[k]);
                if (!ok) {
                    SCM prereq = scm_from_utf8_string(g_type_name(prereqs[k]));
                    g_free(prereqs);
                    scm_misc_error("%define-type", "~A requires ~A",
                                   scm_list_2(scm_from_utf8_string(g_type_name(interfaces[i])),
                                              prereq));
                }
            }
            g_free(prereqs);
        }
    }
    scm_dynwind_end();

    SCM_ASSERT_TYPE(scm_is_false(s_properties) ||
                    scm_is_list(s_properties),
                    s_properties, SCM_ARG3, "%define-type", "list of param specs or #f");

    SCM_ASSERT_TYPE(scm_is_false(s_signals) ||
                    scm_is_list(s_signals),
                    s_signals, SCM_ARG4, "%define-type", "list of signal specs or #f");

    if (scm_is_list(s_properties) && !scm_is_null(s_properties)) {
        n_properties = scm_c_length(s_properties);
        properties = xcalloc(n_properties, sizeof(GParamSpec *));
        SCM iter = s_properties;
        for (size_t i = 0; i < n_properties; i++) {
            properties[i] = gig_paramspec_peek(scm_car(iter));
            iter = scm_cdr(iter);
        }
    }

    if (scm_is_list(s_signals) && !scm_is_null(s_signals)) {
        n_signals = scm_c_length(s_signals);
        size_t n = 0;
        signals = xcalloc(n_signals, sizeof(GigSignalSpec *));
        SCM iter = s_signals;
        for (size_t i = 0; i < n_signals; i++) {
            signals[n] = gig_signalspec_from_obj(scm_car(iter));
            if (signals[n] != NULL)
                n++;
            iter = scm_cdr(iter);
        }
        n_signals = n;
    }

    new_type =
        gig_user_object_define(type_name, parent_type, n_properties, properties, n_signals,
                               signals, n_interfaces, interfaces, s_overrides, s_class_init);
    free(interfaces);
    free(type_name);
    gig_type_define(new_type);
    return gig_type_get_scheme_type(new_type);
}

// Whether GLib can register a type named NAME: it only warns, and
// returns no type, when it can't.
static bool
is_valid_type_name(const char *name)
{
    if (strlen(name) < 3 || !(g_ascii_isalpha(name[0]) || name[0] == '_'))
        return false;
    for (const char *p = name + 1; *p; p++)
        if (!(g_ascii_isalnum(*p) || strchr("-_+", *p)))
            return false;
    return true;
}

static void
signal_lookup(const char *proc, GObject *self,
              SCM signal, SCM detail, unsigned *c_signal, GSignalQuery *query_info,
              GQuark *c_detail)
{
    SCM s_name = gig_signal_ref(signal, GIG_SIGNAL_SLOT_NAME);
    char *name = scm_to_utf8_string(s_name);

    *c_signal = g_signal_lookup(name, G_OBJECT_TYPE(self));
    free(name);

    if (*c_signal == 0)
        scm_misc_error(proc, "~A: unknown signal name ~A",
                       scm_list_2(gig_object_ref(self), s_name));

    g_signal_query(*c_signal, query_info);

    if ((query_info->signal_flags & G_SIGNAL_DETAILED) && scm_is_symbol(detail)) {
        SCM detail_str = scm_symbol_to_string(detail);
        char *_detail = scm_to_utf8_string(detail_str);
        *c_detail = g_quark_from_string(_detail);
        free(_detail);
    }
    else
        *c_detail = 0;
}

static GigSignalClosureMaker signal_closure_maker = NULL;

void
gig_object_set_signal_closure_maker(GigSignalClosureMaker maker)
{
    signal_closure_maker = maker;
}

static SCM
gig_i_scm_connect(SCM self, SCM signal, SCM sdetail, SCM callback, SCM s_after, SCM reserved)
{
    GObject *obj;
    bool after;
    GClosure *closure;
    unsigned long handlerid;
    GSignalQuery query_info;
    unsigned sigid;
    GQuark detail;

    SCM_ASSERT(SCM_IS_A_P(self, gig_object_type()), self, SCM_ARG1, "%connect");
    SCM_ASSERT(SCM_IS_A_P(signal, gig_signal_type), signal, SCM_ARG2, "%connect");

    obj = gig_object_peek(self);

    signal_lookup("%connect", obj, signal, sdetail, &sigid, &query_info, &detail);

    after = !SCM_UNBNDP(s_after) && scm_to_bool(s_after);
    closure = signal_closure_maker ? signal_closure_maker(&query_info, callback) : NULL;
    if (closure == NULL)
        closure = gig_closure_new(callback, gig_signal_ref(signal, GIG_SIGNAL_SLOT_OUTPUT_MASK));

    handlerid = g_signal_connect_closure_by_id(obj, sigid, detail, closure, after);

    return scm_from_ulong(handlerid);
}

static SCM
gig_i_scm_emit(SCM self, SCM signal, SCM s_detail, SCM args)
{
    GObject *obj;
    GValue *values, retval = G_VALUE_INIT;
    GSignalQuery query_info;
    unsigned sigid;
    GQuark detail;
    SCM ret = SCM_EOL;

    SCM_ASSERT(SCM_IS_A_P(self, gig_object_type()), self, SCM_ARG1, "%emit");
    SCM_ASSERT(SCM_IS_A_P(signal, gig_signal_type), signal, SCM_ARG2, "%emit");

    obj = gig_object_peek(self);

    if (SCM_UNBNDP(args))
        args = SCM_EOL;

    signal_lookup("%emit", obj, signal, s_detail, &sigid, &query_info, &detail);

    // The first value after the object is the detail of a detailed
    // signal, unless the signal's arguments need it, as when it is
    // emitted without a detail.
    bool is_detail = (query_info.signal_flags & G_SIGNAL_DETAILED)
        && !(scm_c_length(args) + 1 == query_info.n_params);
    if (!is_detail && !SCM_UNBNDP(s_detail)) {
        args = scm_cons(s_detail, args);
        detail = 0;
    }

    if (scm_c_length(args) != query_info.n_params)
        scm_misc_error("%emit", "~A: signal ~A has ~A params, but ~A were supplied",
                       scm_list_4(self, signal, scm_from_uint32(query_info.n_params),
                                  scm_length(args)));

    values = xcalloc(query_info.n_params + 1, sizeof(GValue));
    // Released here even if a value can't be converted.
    scm_dynwind_begin(0);
    scm_dynwind_unwind_handler(free, values, SCM_F_WIND_EXPLICITLY);
    GigValueArray value_array = { query_info.n_params + 1, values };
    // Registered after free, so it runs before.
    scm_dynwind_unwind_handler(unset_value_array, &value_array, SCM_F_WIND_EXPLICITLY);
    g_value_init(values, G_OBJECT_TYPE(obj));
    gig_value_from_scm_with_error(values, self, "%emit", SCM_ARG1);
    SCM iter = args;
    for (unsigned i = 0; i < query_info.n_params; i++, iter = scm_cdr(iter)) {
        g_value_init(values + i + 1, query_info.param_types[i]);
        gig_value_from_scm_with_error(values + i + 1, scm_car(iter), "%emit", SCM_ARGn);
    }

    if (query_info.return_type != G_TYPE_NONE)
        g_value_init(&retval, query_info.return_type);
    gig_debug("%s - emitting signal", g_signal_name(sigid));
    SCM callerr = gig_callerr_begin();
    g_signal_emitv(values, sigid, detail, &retval);

    if (query_info.return_type != G_TYPE_NONE) {
        ret = scm_cons(gig_value_as_scm(&retval, TRUE), ret);
        g_value_unset(&retval);
    }

    SCM output_mask = gig_signal_ref(signal, GIG_SIGNAL_SLOT_OUTPUT_MASK);
    if (scm_is_bitvector(output_mask)) {
        size_t offset, length;
        gssize pos = 0, inc;
        scm_t_array_handle handle;
        const uint32_t *bits;

        if (scm_c_bitvector_length(output_mask) != query_info.n_params + 1)
            scm_misc_error(NULL, "~S has an invalid bitmask", scm_list_1(signal));

        bits = scm_bitvector_elements(output_mask, &handle, &offset, &length, &inc);
        pos = offset;

        for (unsigned i = 0; i < query_info.n_params + 1; i++, pos += inc) {
            size_t word_pos = pos / 32;
            size_t mask = 1L << (pos % 32);

            if (bits[word_pos] & mask)
                ret = scm_cons(gig_value_as_scm(values + i, TRUE), ret);
        }
        scm_array_handle_release(&handle);
        ret = scm_reverse_x(ret, SCM_EOL);
    }
    scm_dynwind_end();
    // Raised once the values are released.
    gig_callerr_end(callerr);
    if (scm_is_null(ret))
        return SCM_UNSPECIFIED;
    else
        return scm_values(ret);
}

static SCM sym_value;

static SCM do_define_property(const char *, SCM, SCM, SCM);

SCM
gig_property_define(GType type, GIPropertyInfo *info, const char *_namespace)
{
    GParamSpec *prop = NULL;
    SCM s_prop, def;
    SCM defs = SCM_EOL;

    const char *name = g_base_info_get_name(info);
    char *long_name;

    SCM self_type = gig_type_get_scheme_type(type);

    scm_dynwind_begin(0);
    long_name = scm_dynfree(concatenate3(_namespace, ":", name));
    long_name = scm_dynfree(make_scm_name(long_name));

    if (G_TYPE_IS_CLASSED(type)) {
        GObjectClass *_class = g_type_class_ref(type);
        scm_dynwind_unwind_handler(g_type_class_unref, _class, SCM_F_WIND_EXPLICITLY);
        prop = g_object_class_find_property(_class, name);
    }
    else if (G_TYPE_IS_INTERFACE(type)) {
        GTypeInterface *iface = g_type_default_interface_ref(type);
        scm_dynwind_unwind_handler(g_type_default_interface_unref, iface, SCM_F_WIND_EXPLICITLY);
        prop = g_object_interface_find_property(iface, name);
    }
    else
        gig_critical_load("%s is neither class nor interface, but we define properties, wtf?",
                          g_type_name(type));
    if (prop != NULL) {
        GType prop_type = G_PARAM_SPEC_TYPE(prop);
        if (!gig_type_is_registered(prop_type))
            defs = scm_append2(defs, gig_type_define(prop_type));
        s_prop = gig_type_transfer_object(prop_type, prop, GI_TRANSFER_NOTHING);

        SCM top_type = scm_get_top_class();
        def = do_define_property(long_name, s_prop, self_type, top_type);
        if (!SCM_UNBNDP(def))
            defs = scm_cons(def, defs);
        gig_debug_load("%s - bound to property %s.%s", long_name, g_type_name(type), name);
        // No shorthand that would replace Guile's syntax.
        if (scm_is_core_syntax_name(name))
            gig_debug_load("%s - no shorthand %s, which is Guile syntax", long_name, name);
        else {
            def = do_define_property(name, s_prop, self_type, top_type);
            if (!SCM_UNBNDP(def))
                defs = scm_cons(def, defs);
            gig_debug_load("%s - shorthand for %s", name, long_name);
        }
    }
    else
        gig_warning_load("Missing property %s", long_name);

    scm_dynwind_end();
    return defs;
}

static SCM
do_define_property(const char *public_name, SCM prop, SCM self_type, SCM value_type)
{
    static SCM sym_self = SCM_BOOL_F;
    if (!scm_is_true(sym_self))
        sym_self = scm_from_utf8_symbol("self");

    g_return_val_if_fail(public_name != NULL, SCM_UNDEFINED);

    SCM sym_public_name, formals, specializers, generic, proc, setter;

    sym_public_name = scm_from_utf8_symbol(public_name);
    generic =
        scm_ensure_accessor_with_name(scm_default_definition(sym_public_name), sym_public_name);

    // getter
    proc = scm_procedure(prop);
    formals = scm_list_1(sym_self);
    specializers = scm_list_1(self_type);

    scm_add_method(generic, scm_make_method(specializers, formals, proc));

    // setter
    setter = scm_setter(prop);
    formals = scm_list_2(sym_self, sym_value);
    specializers = scm_list_2(self_type, value_type);

    scm_add_method(scm_setter(generic), scm_make_method(specializers, formals, setter));

    scm_define(sym_public_name, generic);
    return sym_public_name;
}

void
gig_init_object()
{
    gig_user_object_properties = g_quark_from_static_string("GigObject::properties");

    sym_value = scm_from_utf8_symbol("value");

    scm_c_define_gsubr("%make-gobject", 1, 1, 0, gig_i_scm_make_gobject);
    scm_c_define_gsubr("%object-get-pspec", 2, 0, 0, gig_i_scm_get_pspec);
    scm_c_define_gsubr("%get-property", 2, 0, 0, gig_i_scm_get_property);
    scm_c_define_gsubr("%set-property!", 3, 0, 0, gig_i_scm_set_property_x);
    scm_c_define_gsubr("set-properties!", 1, 0, 1, gig_i_scm_set_properties_x);
    scm_c_define_gsubr("%connect", 4, 2, 0, gig_i_scm_connect);
    scm_c_define_gsubr("%emit", 2, 1, 1, gig_i_scm_emit);
    scm_c_define_gsubr("%define-object-type", 2, 5, 0, gig_i_scm_define_type);
}
