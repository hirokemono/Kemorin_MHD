/***********************************************************************
 *  kemoview_gtk4_evolution_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_EVOLUTION_MENU_
#define KEMOVIEW_GTK4_EVOLUTION_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_evo_step_menu.h"
#include "kemoview_gtk4_image_format_selector.h"

#include "view_modifier_glfw.h"

struct evolution_save_menu{
    GtkWidget *evoView_Button;
    GtkWidget *evoSave_Button;
    
    GtkWidget *box_evo_save;
};

struct evolution_gtk_menu{
    struct evolution_step_menu   *evo_step_vws;
    struct evolution_switch_menu *evo_switch_vws;
    struct evolution_save_menu   *evo_save_vws;
    
    int istart_evo;
    int iend_evo;
    int inc_evo;
    int i_FPS;
    
    GtkWidget *scroll_evo_menu;
};

/*  prototypes */
struct evolution_gtk_menu * init_evolution_menu_expander(struct kemoviewer_gl_type *kemo_gl,
                                                         GtkWidget *window);

void activate_evolution_menu(struct kemoviewer_gl_type *kemo_gl,
                             struct evolution_gtk_menu *evo_gmenu);
void set_evolution_gtk_menu(struct kemoviewer_gl_type *kemo_gl,
                            struct evolution_gtk_menu *evo_gmenu);
void dealloc_evolution_gtk_menu(struct evolution_gtk_menu *evo_gmenu);

#endif   /* KEMOVIEW_GTK4_EVOLUTION_MENU_ */
