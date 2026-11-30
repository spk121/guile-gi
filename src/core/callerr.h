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

#ifndef CORE_CALLERR_H
#define CORE_CALLERR_H

#include <stdbool.h>
#include <glib.h>
#include <libguile.h>

// Errors raised by Scheme code that C calls back: callbacks, virtual
// function overrides and signal handlers.
//
// They mustn't unwind through C, which may be in the middle of
// something (sorting a list, emitting a signal), so the Scheme code
// runs with gig_callerr_catch, which reports the error and records it.
// Each call from Scheme into C is made between gig_callerr_begin and
// gig_callerr_end, which raises the error recorded meanwhile, once C
// has returned.

// Calls BODY (DATA), catching any error.  Returns true if it raised
// one, which is then reported on the current error port, as raised by
// WHAT, and recorded.
bool gig_callerr_catch(const char *what, SCM (*body)(void *), void *data, SCM *result);

// Around a call into C that may call back into Scheme.
SCM gig_callerr_begin(void);
void gig_callerr_end(SCM saved);

// GErrors and Scheme errors.  A GError from C is raised as a misc-error
// whose data, the last of its arguments, is (DOMAIN CODE): DOMAIN is
// the name of the error's domain as a symbol, such as g-io-error-quark,
// and CODE its integer code.

// Raises ERR, which it frees, as raised by SUBR.
SCM_NORETURN void gig_gerror_raise(const char *subr, GError *err);

// Sets ERROR from the caught error (KEY . ARGS), with the domain and
// code of a GError if it was one.
void gig_gerror_set_from_exception(GError **error, SCM exception, const char *message);
#endif
