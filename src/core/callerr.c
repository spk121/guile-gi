// Copyright (C) 2026 Michael L. Gran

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

#include <glib.h>
#include "callerr.h"

// The error (KEY . ARGS) raised by Scheme code that C called back,
// since the current call into C began; #f if none; unspecified outside
// any call into C, e.g. in a finalizer, where errors are only reported.
// A fluid, so that each thread has its own.
static SCM pending_fluid = SCM_BOOL_F;

static SCM
pending(void)
{
    static size_t init = 0;
    if (g_once_init_enter(&init)) {
        pending_fluid = scm_permanent_object(scm_make_fluid_with_default(SCM_UNSPECIFIED));
        g_once_init_leave(&init, 1);
    }
    return pending_fluid;
}

// The message of the last error reported in this thread, and how many
// times it has been raised again since, as (MESSAGE . COUNT), or #f.
// A sort's comparison, say, may raise the same error many times.
static SCM last_fluid = SCM_BOOL_F;

static SCM
last(void)
{
    static size_t init = 0;
    if (g_once_init_enter(&init)) {
        last_fluid = scm_permanent_object(scm_make_fluid_with_default(SCM_BOOL_F));
        g_once_init_leave(&init, 1);
    }
    return last_fluid;
}

struct catch_data
{
    SCM (*body)(void *);
    void *data;
};

static SCM
catch_body(void *data)
{
    struct catch_data *cd = data;
    return cd->body(cd->data);
}

static SCM
catch_handler(void *data, SCM key, SCM args)
{
    *(SCM *)data = scm_cons(key, args);
    return SCM_UNSPECIFIED;
}

// Where the error was raised, before the stack unwinds.
static SCM
pre_unwind_handler(void *data, SCM key, SCM args)
{
    (void)key;
    (void)args;
    // Leave out the frames of raising it.
    *(SCM *)data = scm_make_stack(SCM_BOOL_T, scm_list_1(scm_from_int(2)));
    return SCM_UNSPECIFIED;
}

static SCM
error_message(SCM error)
{
    SCM args = scm_cdr(error);
    if (scm_ilength(args) >= 3 && scm_is_string(scm_cadr(args))
        && scm_is_true(scm_list_p(scm_caddr(args))))
        return scm_simple_format(SCM_BOOL_F, scm_cadr(args), scm_caddr(args));
    return scm_object_to_string(error, SCM_UNDEFINED);
}

// Reports how many times the last error was raised again, if it was.
static void
report_repeats(void)
{
    SCM l = scm_fluid_ref(last());
    if (scm_is_pair(l) && scm_to_int(scm_cdr(l)) > 0) {
        SCM port = scm_current_error_port();
        bool one = scm_to_int(scm_cdr(l)) == 1;
        scm_simple_format(port, scm_from_utf8_string(one ? "guile-gi: ... raised once more~%"
                                                     : "guile-gi: ... raised ~A more times~%"),
                          one ? SCM_EOL : scm_list_1(scm_cdr(l)));
        scm_set_cdr_x(l, scm_from_int(0));
        scm_force_output(port);
    }
}

bool
gig_callerr_catch(const char *what, SCM (*body)(void *), void *data, SCM *result)
{
    struct catch_data cd = { body, data };
    SCM error = SCM_BOOL_F, stack = SCM_BOOL_F;
    SCM value = scm_c_catch(SCM_BOOL_T, catch_body, &cd, catch_handler, &error,
                            pre_unwind_handler, &stack);
    if (scm_is_false(error)) {
        if (result)
            *result = value;
        return false;
    }

    // The first error is the one raised when C returns.
    SCM current = scm_fluid_ref(pending());
    if (scm_is_false(current))
        scm_fluid_set_x(pending(), error);

    // Each is reported now, as C may go on for a long time before it
    // returns, e.g. in a main loop; one like the last is only counted.
    SCM message = error_message(error);
    SCM l = scm_fluid_ref(last());
    if (scm_is_pair(l) && scm_is_true(scm_string_eq(scm_car(l), message, SCM_UNDEFINED,
                                                    SCM_UNDEFINED, SCM_UNDEFINED,
                                                    SCM_UNDEFINED))) {
        scm_set_cdr_x(l, scm_sum(scm_cdr(l), scm_from_int(1)));
        return true;
    }
    report_repeats();
    scm_fluid_set_x(last(), scm_cons(message, scm_from_int(0)));

    SCM port = scm_current_error_port();
    scm_puts("guile-gi: error in ", port);
    scm_puts(what ? what : "Scheme code called from C", port);
    scm_puts(scm_is_false(current) ? ", raised when C returns: " : ": ", port);
    scm_display(message, port);
    scm_newline(port);
    if (scm_is_true(stack))
        scm_display_backtrace(stack, port, SCM_BOOL_F, SCM_BOOL_F);
    // The error port may be buffered, as it is when it isn't a terminal,
    // and C may not return for a long time.
    scm_force_output(port);

    return true;
}

SCM
gig_callerr_begin(void)
{
    SCM saved = scm_fluid_ref(pending());
    scm_fluid_set_x(pending(), SCM_BOOL_F);
    return saved;
}

void
gig_callerr_end(SCM saved)
{
    report_repeats();
    SCM error = scm_fluid_ref(pending());
    scm_fluid_set_x(pending(), saved);
    if (scm_is_pair(error))
        scm_throw(scm_car(error), scm_cdr(error));
}

void
gig_gerror_raise(const char *subr, GError *err)
{
    // The message is data, not a format string: it may contain '~'.
    SCM message = scm_from_utf8_string(err->message);
    SCM data = scm_list_2(scm_from_utf8_symbol(g_quark_to_string(err->domain)),
                          scm_from_int(err->code));
    g_error_free(err);
    scm_error(scm_misc_error_key, subr, "~A", scm_list_1(message), data);
}

void
gig_gerror_set_from_exception(GError **error, SCM exception, const char *message)
{
    // (SUBR MESSAGE FORMAT-ARGS DATA), whose DATA is (DOMAIN CODE).
    SCM args = scm_cdr(exception);
    SCM data = (scm_ilength(args) == 4) ? scm_cadddr(args) : SCM_BOOL_F;
    if (scm_ilength(data) == 2 && scm_is_symbol(scm_car(data))
        && scm_is_signed_integer(scm_cadr(data), G_MININT, G_MAXINT)) {
        char *domain = scm_to_utf8_string(scm_symbol_to_string(scm_car(data)));
        g_set_error_literal(error, g_quark_from_string(domain), scm_to_int(scm_cadr(data)),
                            message);
        free(domain);
    }
    else
        g_set_error_literal(error, g_quark_from_static_string("guile-gi-scheme-error"), 0,
                            message);
}
