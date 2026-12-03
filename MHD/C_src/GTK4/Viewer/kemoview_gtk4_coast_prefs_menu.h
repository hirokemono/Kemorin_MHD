/***********************************************************************
 *  kemoview_gtk4_coast_prefs_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_COAST_PREFS_MENU_
#define KEMOVIEW_GTK4_COAST_PREFS_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_axis_posi_sel.h"

struct coastline_pref_menu{
    GtkWidget *coastline_pref_button;
    GtkWidget *frame_coastline_pref;
};

/* protytypes */

struct coastline_pref_menu * init_coastline_pref_menu(struct kemoviewer_gl_type *kemo_gl);
void set_coastline_pref_menu(struct kemoviewer_gl_type *kemo_gl,
                             struct coastline_pref_menu *coastline_vws);
void dealloc_coastline_pref_menu(struct coastline_pref_menu *coastline_vws);

#endif /* KEMOVIEW_GTK4_COAST_PREFS_MENU_ */
