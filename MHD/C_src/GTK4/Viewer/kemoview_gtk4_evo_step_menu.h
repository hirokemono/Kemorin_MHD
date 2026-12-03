/***********************************************************************
 *  kemoview_gtk4_evo_step_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_EVO_STEP_MENU_
#define KEMOVIEW_GTK4_EVO_STEP_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

#include "view_modifier_glfw.h"

struct evolution_step_menu{
    int istart_evo;
    int iend_evo;
    int inc_evo;
    int i_FPS;
    
    GtkWidget *spin_evo_start;
    GtkWidget *spin_evo_end;
    GtkWidget *spin_evo_increment;
    GtkWidget *spin_evo_FPS;
    
    GtkWidget *grid_evo_step;
};

struct evolution_switch_menu{
    GtkWidget *switch_timelabel;
    GtkWidget *switch_fileindex;
    
    GtkWidget *grid_evo_switch;
};

/*  prototypes  */

struct evolution_step_menu * init_evoluiton_menu_vbox(struct kemoviewer_gl_type *kemo_gl);
void set_evolution_step_menu(struct evolution_step_menu *evo_step_vws);
void dealloc_evolution_step_menu(struct evolution_step_menu *evo_step_vws);

struct evolution_switch_menu * init_evoluiton_switch_grid(struct kemoviewer_gl_type *kemo_gl);
void set_evolution_switchs(struct kemoviewer_gl_type *kemo_gl,
                           struct evolution_switch_menu *evo_switch_vws);
void dealloc_evolution_switchs(struct evolution_switch_menu *evo_switch_vws);

#endif   /* KEMOVIEW_GTK4_EVO_STEP_MENU_ */
