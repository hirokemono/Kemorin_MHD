/***********************************************************************
 *  kemoview_gtk4_axis_prefs_menu.h
 *  Kemoview_Cocoa
 *
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_AXIS_PREFS_MENU_
#define KEMOVIEW_GTK4_AXIS_PREFS_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "exp_spin_buttons_gtk4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_axis_posi_sel.h"

struct axis_position_menu{
    struct exp_spin_views *axis_thick_vws;
    
    GtkWidget *dropdown_axispos;
    GtkWidget *frame_spin_axis;
};

/* protytypes */

struct axis_position_menu * init_axis_position_menu(struct kemoviewer_gl_type *kemo_sgl);

void set_axis_position_menu(struct kemoviewer_gl_type *kemo_gl,
                            struct axis_position_menu *axis_position_vws);
void dealloc_axis_position_menu(struct axis_position_menu *axis_position_vws);

#endif /* KEMOVIEW_GTK4_AXIS_PREFS_MENU_*/
