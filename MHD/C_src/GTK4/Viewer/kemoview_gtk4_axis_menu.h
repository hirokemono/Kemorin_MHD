/***********************************************************************
 *  kemoview_gtk4_axis_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_AXIS_MENU_
#define KEMOVIEW_GTK4_AXIS_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_fileselector.h"

#include "view_modifier_glfw.h"

struct axis_menu_view{
    GtkWidget *switch_axis;
    GtkWidget *switch_coastline;
    GtkWidget *switch_sph_grid;
    GtkWidget *switch_tangent_cyl;
    
    GtkAdjustment *adj_coast_radius;
    GtkWidget *spin_coast_radius;
    
    GtkAdjustment *adj_ICB_radius;
    GtkWidget *spin_ICB_radius;
    
    GtkWidget *grid_axis;
    GtkWidget *frame_axis;
};

/*  prototypes */

struct axis_menu_view * init_axis_menu_box(struct kemoviewer_gl_type *kemo_gl,
                                           GtkWidget *window);
void set_axis_menu_view(struct kemoviewer_gl_type *kemo_gl,
                        struct axis_menu_view *axis_vws);
void delalloc_axis_menu_view(struct axis_menu_view *axis_vws);

#endif  /* KEMOVIEW_GTK4_AXIS_MENU_ */ 
