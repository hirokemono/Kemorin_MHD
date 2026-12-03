/***********************************************************************
 *  kemoview_gtk4_tube_pref_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_TUBE_PREF_MENU_
#define KEMOVIEW_GTK4_TUBE_PREF_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "exp_spin_buttons_gtk4.h"


struct tube_pref_menu{
    struct exp_spin_views *tube_exp_vws;
    
    GtkWidget *spin_nTubeCorner;
    GtkWidget *spin_cline_thick;
    GtkWidget *spin_cline_digit;
    
    GtkWidget *frame_tube_pref;
};

/* prototypes */

struct tube_pref_menu * init_tube_pref_menu(struct kemoviewer_gl_type *kemo_gl);
void set_tube_pref_menu(struct kemoviewer_gl_type *kemo_gl,
                            struct tube_pref_menu *tube_menu_vws);
void dealloc_tube_pref_menu(struct tube_pref_menu *tube_menu_vws);

#endif /* KEMOVIEW_GTK4_TUBE_PREF_MENU_*/
