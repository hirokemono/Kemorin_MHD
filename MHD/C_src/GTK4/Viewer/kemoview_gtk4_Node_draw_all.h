/***********************************************************************
 *  kemoview_gtk4_Node_draw_all.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_NODE_DRAW_ALL_
#define KEMOVIEW_GTK4_NODE_DRAW_ALL_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "columnview_sw1_chara_gtk4.h"
#include "columnview_draw_node.h"
#include "kemoview_gtk4_Mesh_draw_all.h"

struct show_all_node_menu{
    GtkWidget *button_draw_node;
    GtkWidget *button_hide_node;
    
    GtkWidget *show_all_box;
};

/* prototypes */
struct show_all_node_menu * init_show_all_node_group(struct kemoviewer_gl_type *kemo_gl,
                                                     struct kemo_sw1c_columnview *draw_mesh_vws);

void dealloc_show_all_node_group(struct show_all_node_menu *show_all_node_vws);

#endif /*  KEMOVIEW_GTK4_NODE_DRAW_ALL_  */
