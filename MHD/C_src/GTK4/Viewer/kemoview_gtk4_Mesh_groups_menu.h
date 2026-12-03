/***********************************************************************
 *  kemoview_gtk4_Mesh_groups_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_MESH_GROUPS_MENU_
#define KEMOVIEW_GTK4_MESH_GROUPS_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "columnview_draw_mesh.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_Mesh_draw_all.h"
#include "kemoview_gtk4_Mesh_color_menu.h"

struct mesh_group_menu{
    int iflag_group;
    
    struct show_all_gtk_menu    *all_group_vws;
    struct kemo_sw3c_columnview *draw_group_vws;
    
    GtkWidget *spin_patch_opacity;
    struct mesh_color_menu *patch_color_vws;
    struct mesh_color_menu *grid_color_vws;
    struct mesh_color_menu *node_color_vws;
    
    GtkWidget *group_expander;
};

/* prototypes */
struct mesh_group_menu * init_gtk_mesh_group_menu(struct kemoviewer_gl_type *kemo_gl, 
                                                  GtkWidget *window,
                                                  int iflag_group, 
                                                  const char *menu_label);
void set_gtk_mesh_group_menu(struct kemoviewer_gl_type *kemo_gl, 
                             struct mesh_group_menu *group_gmenu);
void dealloc_mesh_group_menu(struct mesh_group_menu *group_gmenu);

#endif /*  KEMOVIEW_GTK4_MESH_GROUPS_MENU_  */
