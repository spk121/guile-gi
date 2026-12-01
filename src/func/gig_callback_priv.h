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

#ifndef GIG_CALLBACK_H
#define GIG_CALLBACK_H

#include <girepository.h>
#include <libguile.h>
#include "gig_callback.h"
#include "../core.h"

SCM gig_callback_to_scm(const char *name, GICallbackInfo *info, void *proc);
// A C function pointer that calls S_FUNC.  SCOPE says when C is done
// with it: a callback with forever (or no) scope is never freed, and
// can be shared with other conversions of S_FUNC.  DATA_SUPPLIED says
// that guile-gi supplies the callback's user data, which S_FUNC isn't
// given.
void *gig_callback_to_c(const char *name, GICallbackInfo *callback_info, SCM s_func,
                        GIScopeType scope, bool data_supplied);
// Frees a callback that gig_callback_to_c made once C is done with it,
// e.g. when a call that took a callback with call scope returns.
void gig_callback_release(void *callback_ptr);
// For callbacks, with notified scope, that share their user data and
// destroy notify: sets USER_DATA and DESTROY to arguments that free
// them all.
bool gig_callback_take_destroy_notify(void **callback_ptrs, size_t n, void **user_data,
                                      GDestroyNotify *destroy);

GIG_API void gig_init_callback(void);

#endif
