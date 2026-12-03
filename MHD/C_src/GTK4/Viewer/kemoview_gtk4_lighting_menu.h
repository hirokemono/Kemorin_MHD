/***********************************************************************
 *  kemoview_gtk4_lighting_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_LIGHTING_MENU_
#define KEMOVIEW_GTK4_LIGHTING_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "calypso_GTK4.h"
#include "columnview_real3_gtk4.h"
#include "columnview_light_positions.h"
#include "kemoview_gtk4_routines.h"

#include "view_modifier_glfw.h"

struct lighting_menu{
    struct kemo_real3_columnview *light_table_vws;
    
    GtkWidget *lighting_switch;
    GtkWidget *spin_ambient;
    GtkWidget *spin_diffuse;
    GtkWidget *spin_specular;
    GtkWidget *spin_shineness;
    
    GtkWidget *frame_lighting_menu;
};

/* prototypes */

struct lighting_menu * init_lighting_menu(struct kemoviewer_gl_type *kemo_gl,
                                          GtkWidget *pref_window);

void set_lighting_menu(struct kemoviewer_gl_type *kemo_gl,
                       struct lighting_menu *lighting_vws);
void dealloc_lighting_menu(struct lighting_menu *lighting_vws);


#endif /* KEMOVIEW_GTK4_LIGHTING_MENU_ */
