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

#ifndef GIG_OBJECT_H
#define GIG_OBJECT_H

#include <libguile.h>
#include <girepository.h>
#include "../core.h"

SCM gig_property_define(GType type, GIPropertyInfo *info, const char *namespace);

// Makes the closures of signal handlers that connect calls, from the
// signal's introspection data; returns NULL for a signal it has none
// for, whose handler then gets the signal's GValues.
typedef GClosure *(*GigSignalClosureMaker)(const GSignalQuery *query, SCM handler);
void gig_object_set_signal_closure_maker(GigSignalClosureMaker maker);
GIG_API void gig_init_object(void);

#endif
