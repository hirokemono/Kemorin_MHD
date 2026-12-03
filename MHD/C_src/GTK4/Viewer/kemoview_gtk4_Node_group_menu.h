/***********************************************************************
 *  kemoview_gtk4_Node_group_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_NODE_GROUP_MENU_
#define KEMOVIEW_GTK4_NODE_GROUP_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "columnview_draw_node.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_Node_draw_all.h"
#include "kemoview_gtk4_Mesh_color_menu.h"

struct node_group_menu{
    int iflag_group;
    
    struct show_all_node_menu   *all_nod_grp_vws;
    struct kemo_sw1c_columnview *node_group_vws;
    
    struct mesh_color_menu *node_color_vws;
    
    GtkWidget *nod_grp_expander;
};

/* prototypes */
struct node_group_menu * init_gtk_node_group_menu(struct kemoviewer_gl_type *kemo_gl, 
                                                  GtkWidget *window,
                                                  int iflag_group, 
                                                  const char *menu_label);
void set_gtk_node_group_menu(struct kemoviewer_gl_type *kemo_gl, 
                             struct node_group_menu *nod_grp_gmenu);
void dealloc_node_group_menu(struct node_group_menu *nod_grp_gmenu);

#endif /*  KEMOVIEW_GTK4_NODE_GROUP_MENU_  */
