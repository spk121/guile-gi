// Copyright (C) 2018, 2019, 2022 Michael L. Gran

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

#include <string.h>
#include <libguile.h>
#include <girepository.h>
#include "type.h"
#include "func.h"
#include "gig_repository.h"
#include "func/gig_arg_map_priv.h"

static void do_document(GIBaseInfo *info, const char *parent);
GIG_API void gig_init_document(void);


// The field accessors that src/func/gig_field.c defines.
static void
document_fields(GIBaseInfo *container, const char *prefix)
{
    GIInfoType type = g_base_info_get_type(container);
    int n;
    GIFieldInfo *(*get)(GIBaseInfo *, int);
    switch (type) {
    case GI_INFO_TYPE_STRUCT:
    case GI_INFO_TYPE_BOXED:
        n = g_struct_info_get_n_fields(container);
        get = (GIFieldInfo *(*)(GIBaseInfo *, int))g_struct_info_get_field;
        break;
    case GI_INFO_TYPE_UNION:
        n = g_union_info_get_n_fields(container);
        get = (GIFieldInfo *(*)(GIBaseInfo *, int))g_union_info_get_field;
        break;
    case GI_INFO_TYPE_OBJECT:
        n = g_object_info_get_n_fields(container);
        get = (GIFieldInfo *(*)(GIBaseInfo *, int))g_object_info_get_field;
        break;
    default:
        return;
    }
    GType gtype = g_registered_type_info_get_g_type(container);
    if (gtype == G_TYPE_NONE || gtype == G_TYPE_INVALID || !gig_fields_are_reliable(container))
        return;
    for (int i = 0; i < n; i++) {
        GIFieldInfo *fi = get(container, i);
        if (gig_field_is_readable(fi) && !gig_field_is_shadowed(container, fi)) {
            char *name = gig_field_make_name(fi);
            scm_printf(SCM_UNDEFINED, "<field name=\"%s\"><scheme>"
                       "<accessor name=\"%s\" long-name=\"%s:%s\" readable=\"1\" writable=\"%d\"/>"
                       "</scheme></field>", g_base_info_get_name(fi), name, prefix, name,
                       gig_field_is_writable(fi));
            free(name);
        }
        g_base_info_unref(fi);
    }
}

static void
document_nested(GIBaseInfo *parent)
{
#define DOCUMENT_NESTED(N, I)                           \
    do {                                                \
        for (int i = 0; i < N; i++) {                   \
            GIBaseInfo *nested = I(parent, i);          \
            do_document(nested, _namespace);            \
            g_base_info_unref(nested);                  \
        }                                               \
    } while (0)

    char *_namespace = make_scm_name(g_base_info_get_name(parent));
    scm_dynwind_free(_namespace);

    int n_methods, n_properties, n_signals;
    GigRepositoryNested method, property, nested_signal;

    gig_repository_nested_infos(parent, &n_methods, &method, &n_properties, &property,
                                &n_signals, &nested_signal);

    DOCUMENT_NESTED(n_methods, method);
    DOCUMENT_NESTED(n_properties, property);
    DOCUMENT_NESTED(n_signals, nested_signal);

    GIInfoType type = g_base_info_get_type(parent);
    document_fields(parent, _namespace);
    if (type == GI_INFO_TYPE_OBJECT)
        DOCUMENT_NESTED(g_object_info_get_n_vfuncs(parent), g_object_info_get_vfunc);
    else if (type == GI_INFO_TYPE_INTERFACE)
        DOCUMENT_NESTED(g_interface_info_get_n_vfuncs(parent), g_interface_info_get_vfunc);

#undef DOCUMENT_NESTED
}

// What Scheme values a type is, as <value-type kind="KIND" ...>, for
// the documentation to describe.  The kinds are boolean, char (an 8-bit
// integer, which takes a character too), character, integer and real
// (with bits, and unsigned="1"), string, filename (a string in the
// locale's encoding), gtype, enum, flags and object (with class, the
// Scheme class, and type, the GIR's name for it, where it has one),
// pointer, procedure (with type, the callback), bytevector, any (a
// GValue, which holds any value), and array, list and hash-table, with
// a <value-type> for their elements, or keys and values.  nullable="1"
// means #f too.

// " class=\"<CLASS>\" type=\"NS.NAME\"" for the registered type GTYPE.
static void
document_class(GType gtype)
{
    scm_printf(SCM_UNDEFINED, " class=\"&lt;%s&gt;\"", g_type_name(gtype));
    GIBaseInfo *info = g_irepository_find_by_gtype(NULL, gtype);
    if (info) {
        scm_printf(SCM_UNDEFINED, " type=\"%s.%s\"", g_base_info_get_namespace(info),
                   g_base_info_get_name(info));
        g_base_info_unref(info);
    }
}

// A value of the GValue type GTYPE, such as a property's, as
// src/type/gig_value.c converts it.
static void
document_value_type(GType gtype)
{
    GType fundamental = G_TYPE_FUNDAMENTAL(gtype);
    const char *open = "<value-type kind=";

    if (gtype == G_TYPE_GTYPE)
        scm_printf(SCM_UNDEFINED, "%s\"gtype\"/>", open);
    else if (gtype == G_TYPE_STRV)
        scm_printf(SCM_UNDEFINED, "%s\"array\" nullable=\"1\">%s\"string\"/></value-type>",
                   open, open);
    else if (gtype == G_TYPE_GSTRING)
        scm_printf(SCM_UNDEFINED, "%s\"string\" nullable=\"1\"/>", open);
    else if (gtype == G_TYPE_VALUE)
        scm_printf(SCM_UNDEFINED, "%s\"any\"/>", open);
    else {
        switch (fundamental) {
        case G_TYPE_BOOLEAN:
            scm_printf(SCM_UNDEFINED, "%s\"boolean\"/>", open);
            break;
        case G_TYPE_CHAR:
            scm_printf(SCM_UNDEFINED, "%s\"char\"/>", open);
            break;
        case G_TYPE_UCHAR:
            scm_printf(SCM_UNDEFINED, "%s\"char\" unsigned=\"1\"/>", open);
            break;
        case G_TYPE_INT:
        case G_TYPE_UINT:
            scm_printf(SCM_UNDEFINED, "%s\"integer\" bits=\"%zu\"%s/>", open, sizeof(int) * 8,
                       fundamental == G_TYPE_UINT ? " unsigned=\"1\"" : "");
            break;
        case G_TYPE_LONG:
        case G_TYPE_ULONG:
            scm_printf(SCM_UNDEFINED, "%s\"integer\" bits=\"%zu\"%s/>", open, sizeof(long) * 8,
                       fundamental == G_TYPE_ULONG ? " unsigned=\"1\"" : "");
            break;
        case G_TYPE_INT64:
        case G_TYPE_UINT64:
            scm_printf(SCM_UNDEFINED, "%s\"integer\" bits=\"64\"%s/>", open,
                       fundamental == G_TYPE_UINT64 ? " unsigned=\"1\"" : "");
            break;
        case G_TYPE_FLOAT:
            scm_printf(SCM_UNDEFINED, "%s\"real\" bits=\"32\"/>", open);
            break;
        case G_TYPE_DOUBLE:
            scm_printf(SCM_UNDEFINED, "%s\"real\" bits=\"64\"/>", open);
            break;
        case G_TYPE_STRING:
            scm_printf(SCM_UNDEFINED, "%s\"string\" nullable=\"1\"/>", open);
            break;
        case G_TYPE_POINTER:
            scm_printf(SCM_UNDEFINED, "%s\"pointer\"/>", open);
            break;
        case G_TYPE_ENUM:
        case G_TYPE_FLAGS:
            scm_printf(SCM_UNDEFINED, "%s\"%s\"", open,
                       fundamental == G_TYPE_ENUM ? "enum" : "flags");
            document_class(gtype);
            scm_printf(SCM_UNDEFINED, "/>");
            break;
        default:
            scm_printf(SCM_UNDEFINED, "%s\"object\"", open);
            document_class(gtype);
            scm_printf(SCM_UNDEFINED, " nullable=\"1\"/>");
            break;
        }
    }
}

// A value of the type META, as src/func/gig_argument.c converts it for
// an argument or a return value.
static void
document_type(const GigTypeMeta *meta)
{
    GType gtype = meta->gtype;
    GType fundamental = G_TYPE_FUNDAMENTAL(gtype);
    const char *nullable = meta->is_nullable ? " nullable=\"1\"" : "";
    const char *open = "<value-type kind=";

    if (gtype == G_TYPE_NONE || gtype == G_TYPE_INVALID)
        return;
    if (gtype == G_TYPE_PRIV_C_ARRAY || gtype == G_TYPE_ARRAY || gtype == G_TYPE_PTR_ARRAY) {
        scm_printf(SCM_UNDEFINED, "%s\"array\"%s>", open, nullable);
        if (meta->n_params > 0)
            document_type(&meta->params[0]);
        scm_printf(SCM_UNDEFINED, "</value-type>");
    }
    else if (gtype == G_TYPE_BYTE_ARRAY)
        scm_printf(SCM_UNDEFINED, "%s\"bytevector\"%s/>", open, nullable);
    else if (gtype == G_TYPE_HASH_TABLE) {
        scm_printf(SCM_UNDEFINED, "%s\"hash-table\"%s>", open, nullable);
        for (int i = 0; i < meta->n_params; i++)
            document_type(&meta->params[i]);
        scm_printf(SCM_UNDEFINED, "</value-type>");
    }
    else if (gtype == G_TYPE_POINTER) {
        if (meta->pointer_type == GIG_DATA_LIST || meta->pointer_type == GIG_DATA_SLIST) {
            scm_printf(SCM_UNDEFINED, "%s\"list\"%s>", open, nullable);
            if (meta->n_params > 0)
                document_type(&meta->params[0]);
            scm_printf(SCM_UNDEFINED, "</value-type>");
        }
        else if (meta->pointer_type == GIG_DATA_CALLBACK && meta->callable_info)
            scm_printf(SCM_UNDEFINED, "%s\"procedure\" type=\"%s.%s\"%s/>", open,
                       g_base_info_get_namespace(meta->callable_info),
                       g_base_info_get_name(meta->callable_info), nullable);
        else
            scm_printf(SCM_UNDEFINED, "%s\"pointer\"%s/>", open, nullable);
    }
    else if (gtype == G_TYPE_PRIV_FOREIGN_STRUCT)
        scm_printf(SCM_UNDEFINED, "%s\"object\" class=\"&lt;%s&gt;\" type=\"%s.%s\"%s/>", open,
                   gig_foreign_struct_c_name(meta->foreign_struct),
                   gig_foreign_struct_namespace(meta->foreign_struct),
                   gig_foreign_struct_name(meta->foreign_struct), nullable);
    else if ((gtype == G_TYPE_ENUM || gtype == G_TYPE_FLAGS) && meta->enum_info) {
        // Not a GType: guile-gi names its class after the C type.
        char *class_name = gig_type_class_name_from_info(meta->enum_info);
        char *escaped = g_markup_escape_text(class_name, -1);
        scm_printf(SCM_UNDEFINED, "%s\"%s\" class=\"%s\" type=\"%s.%s\"/>", open,
                   gtype == G_TYPE_ENUM ? "enum" : "flags", escaped,
                   g_base_info_get_namespace(meta->enum_info),
                   g_base_info_get_name(meta->enum_info));
        g_free(escaped);
        free(class_name);
    }
    else if (meta->is_unichar)
        scm_printf(SCM_UNDEFINED, "%s\"character\"/>", open);
    else if (gtype == G_TYPE_STRING)
        scm_printf(SCM_UNDEFINED, "%s\"%s\"%s/>", open,
                   meta->pointer_type == GIG_DATA_LOCALE_STRING ? "filename" : "string",
                   nullable);
    else if (fundamental == G_TYPE_INT || fundamental == G_TYPE_UINT)
        // The typelib's integers of any size are G_TYPE_INT or G_TYPE_UINT.
        scm_printf(SCM_UNDEFINED, "%s\"integer\" bits=\"%zu\"%s/>", open, meta->item_size * 8,
                   fundamental == G_TYPE_UINT ? " unsigned=\"1\"" : "");
    else if (fundamental == G_TYPE_BOOLEAN || fundamental == G_TYPE_CHAR
             || fundamental == G_TYPE_UCHAR || fundamental == G_TYPE_INT64
             || fundamental == G_TYPE_UINT64 || fundamental == G_TYPE_LONG
             || fundamental == G_TYPE_ULONG || fundamental == G_TYPE_FLOAT
             || fundamental == G_TYPE_DOUBLE || fundamental == G_TYPE_ENUM
             || fundamental == G_TYPE_FLAGS || gtype == G_TYPE_GTYPE)
        document_value_type(gtype);
    else {
        scm_printf(SCM_UNDEFINED, "%s\"object\"", open);
        document_class(gtype);
        scm_printf(SCM_UNDEFINED, "%s/>", nullable);
    }
}

// The type of INFO's container, as a <value-type>.
static void
document_container_type(GIBaseInfo *info)
{
    GIBaseInfo *container = g_base_info_get_container(info);
    if (container && GI_IS_REGISTERED_TYPE_INFO(container)) {
        GType gtype = g_registered_type_info_get_g_type(container);
        const GigForeignStruct *fs = (gtype == G_TYPE_NONE)
            ? gig_foreign_struct_find(container) : NULL;
        if (fs)
            scm_printf(SCM_UNDEFINED, "<value-type kind=\"object\" class=\"&lt;%s&gt;\""
                       " type=\"%s.%s\"/>", gig_foreign_struct_c_name(fs),
                       g_base_info_get_namespace(container), g_base_info_get_name(container));
        else if (gtype != G_TYPE_NONE && gtype != G_TYPE_INVALID) {
            scm_printf(SCM_UNDEFINED, "<value-type kind=\"object\"");
            document_class(gtype);
            scm_printf(SCM_UNDEFINED, "/>");
        }
    }
}

// The instance of the method INFO, whose class is its container's.
static void
document_self_role(GIBaseInfo *info)
{
    scm_printf(SCM_UNDEFINED, "<instance-parameter name=\"self\">"      // name will be dropped
               "<role kind=\"input\" name=\"self\">");
    document_container_type(info);
    scm_printf(SCM_UNDEFINED, "</role></instance-parameter>");
}

// The class whose implementation of the virtual function INFO its
// procedure calls, as src/func/gig_vfunc.c takes it: its container,
// or a class that derives from it, or, if its container is an
// interface, a class that implements it.
static void
document_implementor_role(GIBaseInfo *info)
{
    GIBaseInfo *container = g_base_info_get_container(info);
    bool interface = container && g_base_info_get_type(container) == GI_INFO_TYPE_INTERFACE;
    scm_printf(SCM_UNDEFINED, "<parameter name=\"implementor\">"
               "<role kind=\"implementor\" name=\"implementor\"%s>",
               interface ? " interface=\"1\"" : "");
    document_container_type(info);
    scm_printf(SCM_UNDEFINED, "</role></parameter>");
}

// The return value of ARG_MAP, whose role is KIND.
static void
document_return_role(const GigArgMap *arg_map, const char *kind)
{
    scm_printf(SCM_UNDEFINED, "<return-value><role kind=\"%s\" name=\"%%return\">", kind);
    document_type(&arg_map->return_val.meta);
    scm_printf(SCM_UNDEFINED, "</role></return-value>");
}

// The type of the value of the property INFO, as the GParamSpec of its
// class or interface has it, or G_TYPE_INVALID.
static GType
property_value_type(GIPropertyInfo *info)
{
    GIBaseInfo *container = g_base_info_get_container(info);
    if (container == NULL || !GI_IS_REGISTERED_TYPE_INFO(container))
        return G_TYPE_INVALID;
    GType gtype = g_registered_type_info_get_g_type(container);
    GParamSpec *pspec = NULL;
    if (G_TYPE_IS_OBJECT(gtype)) {
        GObjectClass *klass = g_type_class_ref(gtype);
        pspec = g_object_class_find_property(klass, g_base_info_get_name(info));
        g_type_class_unref(klass);
    }
    else if (G_TYPE_IS_INTERFACE(gtype)) {
        void *iface = g_type_default_interface_ref(gtype);
        pspec = g_object_interface_find_property(iface, g_base_info_get_name(info));
        g_type_default_interface_unref(iface);
    }
    return pspec ? G_PARAM_SPEC_VALUE_TYPE(pspec) : G_TYPE_INVALID;
}

// Describes ENTRY's role in the Scheme procedure that src/func makes
// from ARG_MAP: an argument (input), a value it returns (output), both
// (inout), a struct that is passed, filled in by C and returned
// (filled), the length of an array (length), what guile-gi supplies
// for a callback (supplied), or an output that is not returned
// (skipped).
static void
document_role(const GigArgMap *arg_map, GigArgMapEntry *entry)
{
    char *name = make_scm_name(entry->name);
    bool returned = entry->is_c_output
        && gig_amap_output_is_returned(arg_map, entry->c_output_pos);
    const char *kind;

    if (entry->tuple == GIG_ARG_TUPLE_CALLBACK_DATA)
        kind = "supplied";
    else if (entry->tuple == GIG_ARG_TUPLE_ARRAY_SIZE)
        kind = "length";
    else {
        switch (entry->s_direction) {
        case GIG_ARG_DIRECTION_INPUT:
            kind = "input";
            break;
        case GIG_ARG_DIRECTION_INOUT:
            kind = returned ? "inout" : "input";
            break;
        case GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT:
            kind = returned ? "filled" : "input";
            break;
        case GIG_ARG_DIRECTION_OUTPUT:
            kind = returned ? "output" : "skipped";
            break;
        default:
            kind = "skipped";
            break;
        }
    }

    scm_printf(SCM_UNDEFINED, "<role kind=\"%s\" name=\"%s\"", kind, name);
    if (entry->tuple == GIG_ARG_TUPLE_ARRAY_SIZE && entry->parent) {
        char *parent = make_scm_name(entry->parent->name);
        scm_printf(SCM_UNDEFINED, " parent=\"%s\"", parent);
        free(parent);
    }
    if (entry->is_s_input && entry->presence == GIG_ARG_PRESENCE_OPTIONAL)
        scm_printf(SCM_UNDEFINED, " optional=\"1\"");
    scm_printf(SCM_UNDEFINED, ">");
    // What guile-gi supplies, and what isn't returned, has no type a
    // caller needs to know.
    if (strcmp(kind, "supplied") != 0 && strcmp(kind, "length") != 0
        && strcmp(kind, "skipped") != 0)
        document_type(&entry->meta);
    scm_printf(SCM_UNDEFINED, "</role>");
    free(name);
}

static void
document_arg_entry(const char *kind, GigArgMapEntry *entry, bool optional)
{
    char *name = make_scm_name(entry->name);
    scm_dynwind_free(name);
    scm_printf(SCM_UNDEFINED, "<%s name=\"%s\" c:name=\"%s\"%s>", kind, name, entry->name,
               optional ? " optional=\"1\"" : "");
    scm_printf(SCM_UNDEFINED, "</%s>", kind);
}

// One procedure that src/type/gig_foreign_struct.c defines: its
// arguments, and its return value if RET is not NULL.
static void
document_foreign_procedure(const char *name, const char **args, size_t n_args,
                           size_t n_required, const char *ret)
{
    scm_printf(SCM_UNDEFINED, "<function name=\"%s\"><scheme><procedure name=\"%s\">",
               name, name);
    for (size_t i = 0; i < n_args; i++) {
        char *arg = make_scm_name(args[i]);
        scm_printf(SCM_UNDEFINED, "<argument name=\"%s\" c:name=\"%s\"%s></argument>", arg,
                   args[i], i >= n_required ? " optional=\"1\"" : "");
        free(arg);
    }
    if (ret != NULL) {
        char *r = make_scm_name(ret);
        scm_printf(SCM_UNDEFINED, "<return name=\"%s\" c:name=\"%s\"></return>", r, ret);
        free(r);
    }
    scm_printf(SCM_UNDEFINED, "</procedure></scheme></function>");
}

// A plain struct without a GType that guile-gi wraps as a foreign
// object: its class, constructor, field accessors and methods.
static void
document_foreign_struct(GIBaseInfo *info, const GigForeignStruct *fs)
{
    char *prefix = make_scm_name(gig_foreign_struct_name(fs));
    char *name;
    size_t n = gig_foreign_struct_n_fields(fs);
    const char *self = "self";

    scm_printf(SCM_UNDEFINED, "<record name=\"%s\">", g_base_info_get_name(info));
    scm_printf(SCM_UNDEFINED, "<scheme><type name=\"&lt;%s&gt;\" /></scheme>",
               gig_foreign_struct_c_name(fs));

    if (gig_foreign_struct_is_opaque(fs)) {
        const char *ptr = "pointer";
        name = concatenate("pointer->", prefix);
        document_foreign_procedure(name, &ptr, 1, 1, "struct");
        free(name);
    }
    else {
        const char **fields = xcalloc(n, sizeof(char *));
        for (size_t i = 0; i < n; i++)
            fields[i] = gig_foreign_struct_field_name(fs, i);
        bool read_only = gig_foreign_struct_is_read_only(fs);
        if (!read_only) {
            name = concatenate("make-", prefix);
            document_foreign_procedure(name, fields, n, 0, "struct");
            free(name);
        }

        for (size_t i = 0; i < n; i++) {
            char *field = make_scm_name(fields[i]);
            const char *setter_args[2] = { self, fields[i] };
            name = concatenate3(prefix, ":", field);
            document_foreign_procedure(name, &self, 1, 1, fields[i]);
            free(name);
            if (!read_only) {
                name = concatenate4(prefix, ":set-", field, "!");
                document_foreign_procedure(name, setter_args, 2, 2, NULL);
                free(name);
            }
            free(field);
        }
        free(fields);
    }
    free(prefix);

    document_nested(info);
    scm_printf(SCM_UNDEFINED, "</record>");
}

// The Scheme procedure that C calls, which ARG_MAP describes: a
// signal's handler, a virtual function's override or a callback.  It
// gets the instance first, if INFO has one, then each Scheme input,
// and returns the return value, unless it is void, then each output
// other than the caller-allocated ones, which it fills in, as
// src/func/gig_callback.c does.
static void
document_call(const char *name, const char *attrs, GICallableInfo *info, GigArgMap *arg_map)
{
    int req, opt, in, out;
    scm_printf(SCM_UNDEFINED, "<call name=\"%s\"%s>", name, attrs);
    if (g_callable_info_is_method(info))
        scm_printf(SCM_UNDEFINED, "<argument name=\"self\"></argument>");
    gig_amap_s_input_count(arg_map, &req, &opt);
    // C passes every argument, so none is optional.
    for (int i = 0; i < req + opt; i++)
        document_arg_entry("argument", gig_amap_get_input_entry_by_s(arg_map, i), false);
    if (arg_map->return_val.meta.gtype != G_TYPE_NONE)
        document_arg_entry("return", &arg_map->return_val, false);
    gig_amap_c_count(arg_map, &in, &out);
    for (int i = 0; i < out; i++) {
        GigArgMapEntry *entry = gig_amap_get_output_entry_by_c(arg_map, i);
        if (entry->is_s_output && entry->s_direction != GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT)
            document_arg_entry("return", entry, false);
    }
    scm_printf(SCM_UNDEFINED, "</call>");
}

// The role of each parameter of a procedure that C calls.
static void
document_call_roles(GICallableInfo *info, GigArgMap *arg_map)
{
    scm_printf(SCM_UNDEFINED, "<parameters>");
    if (g_callable_info_is_method(info))
        document_self_role(info);
    for (int i = 0; i < arg_map->len; i++) {
        GigArgMapEntry *entry = arg_map->pdata + i;
        const char *kind;
        if (entry->tuple == GIG_ARG_TUPLE_CALLBACK_DATA)
            kind = "own-data";
        else if (entry->tuple == GIG_ARG_TUPLE_ARRAY_SIZE)
            kind = "length";
        else if (entry->s_direction == GIG_ARG_DIRECTION_INPUT
                 || entry->s_direction == GIG_ARG_DIRECTION_PREALLOCATED_OUTPUT)
            kind = (entry->s_direction == GIG_ARG_DIRECTION_INPUT) ? "input" : "fill";
        else if (entry->s_direction == GIG_ARG_DIRECTION_INOUT)
            kind = "inout";
        else
            kind = "output";
        char *name = make_scm_name(entry->name);
        scm_printf(SCM_UNDEFINED, "<parameter name=\"%s\"><role kind=\"%s\" name=\"%s\"",
                   entry->name, kind, name);
        if (entry->tuple == GIG_ARG_TUPLE_ARRAY_SIZE && entry->parent) {
            char *parent = make_scm_name(entry->parent->name);
            scm_printf(SCM_UNDEFINED, " parent=\"%s\"", parent);
            free(parent);
        }
        scm_printf(SCM_UNDEFINED, ">");
        if (entry->tuple != GIG_ARG_TUPLE_CALLBACK_DATA && entry->tuple != GIG_ARG_TUPLE_ARRAY_SIZE)
            document_type(&entry->meta);
        scm_printf(SCM_UNDEFINED, "</role></parameter>");
        free(name);
    }
    scm_printf(SCM_UNDEFINED, "</parameters>");
    if (arg_map->return_val.meta.gtype != G_TYPE_NONE)
        document_return_role(arg_map, "output");
}

static void
do_document(GIBaseInfo *info, const char *_namespace)
{
#define FUNC "%document"
    char *scheme_name;
    const char *kind;
    GigArgMap *arg_map;
    int in, out, req, opt;
    GIInfoType type = g_base_info_get_type(info);

    scm_dynwind_begin(0);
    switch (type) {
    case GI_INFO_TYPE_FUNCTION:
    case GI_INFO_TYPE_VFUNC:
    {
        // A virtual function's procedure takes the class whose
        // implementation to call, then the instance.
        bool is_vfunc = (type == GI_INFO_TYPE_VFUNC);
        if (is_vfunc)
            kind = "virtual-method";
        else if (g_callable_info_is_method(info))
            kind = "method";
        else
            kind = "function";

        arg_map = gig_amap_new(NULL, info);
        if (arg_map)
            scm_dynwind_unwind_handler((scm_t_pointer_finalizer) gig_amap_free,
                                       arg_map, SCM_F_WIND_EXPLICITLY);
        else
            break;


        if (is_vfunc)
            scm_printf(SCM_UNDEFINED, "<%s name=\"%s\">", kind, g_base_info_get_name(info));
        else
            // The C name, by which C documentation refers to it.
            scm_printf(SCM_UNDEFINED, "<%s name=\"%s\" c:identifier=\"%s\">", kind,
                       g_base_info_get_name(info), g_function_info_get_symbol(info));
        scheme_name = scm_dynfree(gig_callable_info_make_name(info, NULL));

        if (is_vfunc)
            scm_printf(SCM_UNDEFINED, "<scheme><procedure name=\"%s:do-%s\">",
                       _namespace, scm_dynfree(make_scm_name(g_base_info_get_name(info))));
        else if (g_callable_info_is_method(info) && scm_is_core_syntax_name(scheme_name))
            // It has no shorthand, which would replace Guile's syntax.
            scm_printf(SCM_UNDEFINED, "<scheme><procedure name=\"%s:%s\">", _namespace,
                       scheme_name);
        else if (g_callable_info_is_method(info))
            scm_printf(SCM_UNDEFINED, "<scheme><procedure name=\"%s\" long-name=\"%s:%s\">",
                       scheme_name, _namespace, scheme_name);
        else if (_namespace != NULL)
            scm_printf(SCM_UNDEFINED, "<scheme><procedure name=\"%s:%s\">", _namespace,
                       scheme_name);
        else
            scm_printf(SCM_UNDEFINED, "<scheme><procedure name=\"%s\">", scheme_name);

        gig_amap_c_count(arg_map, &in, &out);
        gig_amap_s_input_count(arg_map, &req, &opt);

        if (is_vfunc)
            scm_printf(SCM_UNDEFINED, "<argument name=\"implementor\"></argument>");
        if (g_callable_info_is_method(info)) {
            scm_printf(SCM_UNDEFINED, "<argument name=\"self\">");
            scm_printf(SCM_UNDEFINED, "</argument>");
        }
        // These must describe the procedure that src/func builds from
        // the same argument map: the Scheme inputs in order, of which
        // the trailing OPT may be omitted...
        for (int i = 0; i < req + opt; i++) {
            GigArgMapEntry *entry = gig_amap_get_input_entry_by_s(arg_map, i);
            document_arg_entry("argument", entry, i >= req);
        }
        // ...and its values: the return value, unless void or skipped,
        // then each C output that is returned to Scheme, as
        // convert_output_args decides.  Outputs that only give an array's
        // length, and skipped outputs, are not.
        if (gig_amap_return_is_returned(arg_map))
            document_arg_entry("return", &arg_map->return_val, false);

        for (int i = 0; i < out; i++) {
            if (!gig_amap_output_is_returned(arg_map, i))
                continue;
            GigArgMapEntry *entry = gig_amap_get_output_entry_by_c(arg_map, i);
            document_arg_entry("return", entry, false);
        }
        scm_printf(SCM_UNDEFINED, "</procedure>");
        if (is_vfunc) {
            // How an override, given to register-type's #:vfuncs, is
            // called, as src/func/gig_vfunc.c makes its closure, or,
            // with reserved="true", that register-type refuses one.
            GigArgMap *override = gig_amap_new_for_procedure(NULL, info, false);
            if (override) {
                char *vfunc = make_scm_name(g_base_info_get_name(info));
                char *attrs = g_strdup_printf(" vfunc=\"%s\"%s", vfunc,
                                              gig_vfunc_is_reserved(info)
                                              ? " reserved=\"true\"" : "");
                document_call("procedure", attrs, info, override);
                g_free(attrs);
                free(vfunc);
                gig_amap_free(override);
            }
        }
        scm_printf(SCM_UNDEFINED, "</scheme>");

        // Each C parameter's role in the Scheme procedure.
        scm_printf(SCM_UNDEFINED, "<parameters>");
        if (is_vfunc)
            document_implementor_role(info);
        if (g_callable_info_is_method(info))
            document_self_role(info);

        for (int i = 0; i < arg_map->len; i++) {
            GigArgMapEntry *entry = arg_map->pdata + i;
            scm_printf(SCM_UNDEFINED, "<parameter name=\"%s\">", entry->name);
            document_role(arg_map, entry);
            scm_printf(SCM_UNDEFINED, "</parameter>");
        }
        scm_printf(SCM_UNDEFINED, "</parameters>");
        if (gig_amap_return_is_returned(arg_map))
            document_return_role(arg_map, "output");
        else if (arg_map->return_val.meta.gtype != G_TYPE_NONE)
            scm_printf(SCM_UNDEFINED, "<return-value><role kind=\"skipped\" /></return-value>");
        scm_printf(SCM_UNDEFINED, "</%s>", kind);

        break;
    }

    case GI_INFO_TYPE_STRUCT:
    case GI_INFO_TYPE_BOXED:
    case GI_INFO_TYPE_OBJECT:
    case GI_INFO_TYPE_INTERFACE:
    case GI_INFO_TYPE_UNION:
    {
        GType gtype = g_registered_type_info_get_g_type(info);
        if (gtype == G_TYPE_NONE) {
            const GigForeignStruct *fs = gig_foreign_struct_find(info);
            if (fs != NULL)
                document_foreign_struct(info, fs);
            break;
        }

        switch (type) {
        case GI_INFO_TYPE_STRUCT:
        case GI_INFO_TYPE_BOXED:
            kind = "record";
            break;
        case GI_INFO_TYPE_UNION:
            kind = "union";
            break;
        case GI_INFO_TYPE_INTERFACE:
            kind = "interface";
            break;
        case GI_INFO_TYPE_OBJECT:
            kind = "class";
            break;
        default:
            assert_not_reached();
        }

        scm_printf(SCM_UNDEFINED, "<%s name=\"%s\">", kind, g_base_info_get_name(info));
        scm_printf(SCM_UNDEFINED, "<scheme><type name=\"&lt;%s&gt;\" /></scheme>",
                   g_type_name(gtype));

        document_nested(info);

        scm_printf(SCM_UNDEFINED, "</%s>", kind);
        break;
    }

    case GI_INFO_TYPE_ENUM:
    case GI_INFO_TYPE_FLAGS:
    {
        if (type == GI_INFO_TYPE_FLAGS)
            kind = "bitfield";
        else
            kind = "enumeration";

        scm_printf(SCM_UNDEFINED, "<%s name=\"%s\">", kind, g_base_info_get_name(info));

        GType gtype = g_registered_type_info_get_g_type(info);

        scm_printf(SCM_UNDEFINED, "<scheme>");

        if (gtype != G_TYPE_NONE)
            scm_printf(SCM_UNDEFINED, "<type name=\"&lt;%s&gt;\" />", g_type_name(gtype));
        else {
            // Not a GType: guile-gi names its class after the C type.
            char *class_name = gig_type_class_name_from_info(info);
            char *escaped = g_markup_escape_text(class_name, -1);
            scm_printf(SCM_UNDEFINED, "<type name=\"%s\" />", escaped);
            g_free(escaped);
            free(class_name);
        }

        scm_printf(SCM_UNDEFINED, "</scheme>");

        document_nested(info);

        int n_values = g_enum_info_get_n_values(info);
        for (int i = 0; i < n_values; i++) {
            GIValueInfo *value = g_enum_info_get_value(info, i);
            do_document(value, g_base_info_get_name(info));
            g_base_info_unref(value);
        }

        scm_printf(SCM_UNDEFINED, "</%s>", kind);
    }
        break;

    case GI_INFO_TYPE_SIGNAL:
    {
        // The signal, as connect takes it, and how its handler is
        // called, as src/func/gig_callback.c makes its closure.
        arg_map = gig_amap_new_for_procedure(NULL, info, false);
        if (arg_map == NULL)
            break;
        scm_dynwind_unwind_handler((scm_t_pointer_finalizer) gig_amap_free,
                                   arg_map, SCM_F_WIND_EXPLICITLY);
        scheme_name = scm_dynfree(gig_callable_info_make_name(info, NULL));
        scm_printf(SCM_UNDEFINED, "<signal name=\"%s\"><scheme>", g_base_info_get_name(info));
        if (scm_is_core_syntax_name(scheme_name))
            scm_printf(SCM_UNDEFINED, "<value name=\"%s:%s\"/>", _namespace, scheme_name);
        else
            scm_printf(SCM_UNDEFINED, "<value name=\"%s\" long-name=\"%s:%s\"/>",
                       scheme_name, _namespace, scheme_name);
        document_call("handler", "", info, arg_map);
        scm_printf(SCM_UNDEFINED, "</scheme>");
        document_call_roles(info, arg_map);
        scm_printf(SCM_UNDEFINED, "</signal>");
        break;
    }
    case GI_INFO_TYPE_CALLBACK:
    {
        // How a procedure passed for this callback is called.  If the
        // function that takes it has user data for it, guile-gi
        // supplies the user data, which the procedure doesn't get.
        arg_map = gig_amap_new_for_procedure(NULL, info, true);
        if (arg_map == NULL)
            break;
        scm_dynwind_unwind_handler((scm_t_pointer_finalizer) gig_amap_free,
                                   arg_map, SCM_F_WIND_EXPLICITLY);
        GigArgMap *unsupplied = gig_amap_new_for_procedure(NULL, info, false);
        const char *own_data = NULL;
        if (unsupplied) {
            for (int i = 0; i < arg_map->len; i++)
                if (arg_map->pdata[i].tuple == GIG_ARG_TUPLE_CALLBACK_DATA
                    && unsupplied->pdata[i].tuple != GIG_ARG_TUPLE_CALLBACK_DATA)
                    own_data = arg_map->pdata[i].name;
        }
        char *attrs = NULL;
        if (own_data) {
            char *data = make_scm_name(own_data);
            attrs = g_strdup_printf(" user-data=\"%s\"", data);
            free(data);
        }
        scm_printf(SCM_UNDEFINED, "<callback name=\"%s\"><scheme>", g_base_info_get_name(info));
        document_call("procedure", attrs ? attrs : "", info, arg_map);
        scm_printf(SCM_UNDEFINED, "</scheme>");
        document_call_roles(info, arg_map);
        scm_printf(SCM_UNDEFINED, "</callback>");
        g_free(attrs);
        if (unsupplied)
            gig_amap_free(unsupplied);
        break;
    }
    case GI_INFO_TYPE_PROPERTY:
    {
        const char *name = g_base_info_get_name(info);
        GParamFlags flags = g_property_info_get_flags(info);
        scm_printf(SCM_UNDEFINED, "<property name=\"%s\"><scheme>"
                   "<accessor name=\"%s\" long-name=\"%s:%s\" readable=\"%d\" writable=\"%d\">",
                   name, name, _namespace, name,
                   ((flags & G_PARAM_READABLE) != 0), ((flags & G_PARAM_WRITABLE) != 0));
        // Its value's type, which the class's GParamSpec says.
        GType value_type = property_value_type(info);
        if (value_type != G_TYPE_INVALID)
            document_value_type(value_type);
        scm_printf(SCM_UNDEFINED, "</accessor></scheme></property>");
        break;
    }
    case GI_INFO_TYPE_VALUE:
    {
        scheme_name = scm_dynfree(make_scm_name(g_base_info_get_name(info)));
        scm_printf(SCM_UNDEFINED, "<member name=\"%s\">", g_base_info_get_name(info));
        scm_printf(SCM_UNDEFINED, "<scheme><symbol name=\"%s\"", scheme_name);
        GIAttributeIter iter = { 0, };
        char *name, *value;
        while (g_base_info_iterate_attributes(info, &iter, &name, &value)) {
            // Attribute values are arbitrary text from the typelib.
            char *_name = g_markup_escape_text(name, -1);
            char *_value = g_markup_escape_text(value, -1);
            scm_printf(SCM_UNDEFINED, " %s=\"%s\"", _name, _value);
            g_free(_name);
            g_free(_value);
        }
        scm_printf(SCM_UNDEFINED, "/></scheme></member>");
    }
        break;
    case GI_INFO_TYPE_FIELD:
    case GI_INFO_TYPE_CONSTANT:
    case GI_INFO_TYPE_ARG:
    case GI_INFO_TYPE_TYPE:
        break;
    case GI_INFO_TYPE_INVALID:
    case GI_INFO_TYPE_INVALID_0:
    default:
        gig_critical("Unsupported irepository type %d", type);
        break;
    }
    scm_dynwind_end();
#undef FUNC
}

static SCM
_document(SCM info)
{
    GIBaseInfo *real_info = (GIBaseInfo *)gig_type_peek_object(info);
    if (real_info == NULL)
        scm_wrong_type_arg_msg("%document", SCM_ARG1, info, "GIBaseInfo");
    do_document(real_info, NULL);
    return SCM_UNSPECIFIED;
}

GIG_API void
gig_init_document()
{
    scm_c_define_gsubr("%document", 1, 0, 0, _document);
}
