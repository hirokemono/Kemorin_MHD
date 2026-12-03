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
#include "kemoview_gtk4_fileselector.h"
#include "kemoview_gtk4_evolution_menu.h"
#include "kemoview_gtk4_rotation_menu.h"
#include "kemoview_gtk4_rotation_expander.h"
#include "kemoview_gtk4_quilt_menu.h"
#include "kemoview_gtk4_axis_menu.h"
#include "kemoview_gtk4_Fline_window.h"
#include "kemoview_gtk4_Tracer_window.h"
#include "kemoview_gtk4_preference_menu.h"
#include "kemoview_gtk4_viewmatrix_menu.h"
#include "kemoview_gtk4_viewmode_menu.h"
#include "kemoview_gtk4_menu_button.h"
#include "kemoview_gtk4_pref_window.h"
#include "kemoview_gtk4_PSF_window.h"
#include "kemoview_gtk4_Fline_window.h"
#include "kemoview_gtk4_Tracer_window.h"
#include "kemoview_gtk4_Mesh_window.h"
#include "kemoview_gtk4_views.h"


/*  prototypes */
int open_kemoviewer_file_glfw(struct kemoviewer_gl_type *kemo_gl,
                              struct kv_string *filename, 
                              struct kemoviewer_gtk_views *mbot,
                              GtkWidget *main_window);

GtkWidget * make_gtk4_main_menu_box(struct kemoviewer_gtk_views *mbot,
                                    GtkWidget *quitButton, GtkWidget *main_window,
                                    struct kemoviewer_gl_type *kemo_gl);

#endif
