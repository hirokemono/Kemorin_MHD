/***********************************************************************
 *  kemoview_gtk4_views.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_VIEWS_
#define KEMOVIEW_GTK4_VIEWS_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_PSF_window.h"
#include "kemoview_gtk4_Fline_window.h"
#include "kemoview_gtk4_Tracer_window.h"
#include "kemoview_gtk4_Mesh_window.h"
#include "kemoview_gtk4_viewmatrix_menu.h"
#include "kemoview_gtk4_viewmode_menu.h"
#include "kemoview_gtk4_pref_window.h"
#include "kemoview_gtk4_rotation_expander.h"
#include "kemoview_gtk4_axis_menu.h"
#include "kemoview_gtk4_quilt_menu.h"

struct submenu_windows{
    struct psf_gtk_window_view    *psf_win_vws;
    struct fline_gtk_window_view  *fline_win_vws;
    struct tracer_gtk_window_view *tracer_win_vws;
    struct mesh_gtk_window_view   *mesh_win_vws;
};
 

struct kemoviewer_gtk_views{
    int id_current[1];
    
    struct submenu_windows        *submenu_vws;
    
    struct psf_gtk_window_view    *psf_win_vws;
    struct fline_gtk_window_view  *fline_win_vws;
    struct tracer_gtk_window_view *tracer_win_vws;
    struct mesh_gtk_window_view   *mesh_win_vws;
    struct evolution_gtk_menu     *evo_gmenu;
    struct rotation_gtk_menu      *rot_gmenu;
    struct preference_window      *pref_gmenu;
    struct viewmode_button_menu   *viewmode_vws;
    struct axis_menu_view         *axis_vws;
    
    GtkWidget *expander_view;
    struct view_widgets *view_menu;
    struct quilt_gtk_menu *quilt_gmenu;    
};

/*  prototypes */
struct submenu_windows * alloc_submenu_windows(void);
void dealloc_submenu_windows(struct submenu_windows *submenu_vws);

struct kemoviewer_gtk_views * alloc_kemoviewer_gtk_views(struct kemoviewer_type *kemoviewer_data);
void dealloc_kemoviewer_gtk_views(struct kemoviewer_gtk_views *mbot);

#endif  /*  KEMOVIEW_GTK4_VIEWS_  */
