/***********************************************************************
 *  kemoview_gtk4_main_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_MAIN_MENU_
#define KEMOVIEW_GTK4_MAIN_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_evolution_menu.h"
#include "kemoview_gtk4_rotation_menu.h"
#include "kemoview_gtk4_rotation_expander.h"
#include "kemoview_gtk4_quilt_menu.h"
#include "kemoview_gtk4_axis_menu.h"
#include "kemoview_gtk4_preference_menu.h"
#include "kemoview_gtk4_viewmatrix_menu.h"
#include "kemoview_gtk4_viewmode_menu.h"
#include "kemoview_gtk4_menu_button.h"

#include "kemoview_gtk4_pref_window.h"
#include "kemoview_gtk4_PSF_window.h"
#include "kemoview_gtk4_Fline_window.h"
#include "kemoview_gtk4_Tracer_window.h"
#include "kemoview_gtk4_Mesh_window.h"

struct main_menu_views{
    struct evolution_gtk_menu     *evo_gmenu;
    struct rotation_gtk_menu      *rot_gmenu;
    struct viewmode_button_menu   *viewmode_vws;
    struct axis_menu_view         *axis_vws;
    struct view_widgets           *view_menu;
    struct quilt_gtk_menu         *quilt_gmenu;
    
    GtkWidget *box_main_menu;
};


/*  prototypes */
struct main_menu_views * alloc_main_menu_views(void);
void dealloc_main_menu_views(struct main_menu_views *menu_vws);

void make_gtk4_main_menu_box(struct kemoviewer_gl_type *kemo_gl,
                             struct main_menu_views *menu_vws,
                             GtkWidget *main_window);
void set_gtk4_main_menu_box(struct kemoviewer_gl_type *kemo_gl,
                            struct main_menu_views *menu_vws,
                            GtkWidget *main_window);

#endif
