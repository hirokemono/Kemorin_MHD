/***********************************************************************
 *  kemoview_gtk4_Node_group_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_Node_group_menu.h"

static struct node_group_menu * alloc_node_group_menu(int iflag_group){
    struct node_group_menu *nod_grp_gmenu;
    nod_grp_gmenu = (struct node_group_menu *) malloc(sizeof(struct node_group_menu));
    if (nod_grp_gmenu == NULL) {
        printf("malloc error for node_group_menu \n");
        exit(0);
    }
    nod_grp_gmenu->iflag_group = iflag_group;
    return nod_grp_gmenu;
};

static GtkWidget * init_draw_node_group_box(struct kemoviewer_gl_type *kemo_gl,
                                            GtkWidget *window,
                                            struct node_group_menu *nod_grp_gmenu){
    nod_grp_gmenu->node_group_vws = init_node_group_list_box(kemo_gl, window);
    nod_grp_gmenu->all_nod_grp_vws = init_show_all_node_group(kemo_gl, 
                                                              nod_grp_gmenu->node_group_vws);
    
    GtkWidget *draw_domain_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(draw_domain_box), nod_grp_gmenu->node_group_vws->sw1c_view_scroll);
    gtk_box_append(GTK_BOX(draw_domain_box), nod_grp_gmenu->all_nod_grp_vws->show_all_box);
    
    return wrap_into_scrollbox_gtk4(480, 420, draw_domain_box);
}

struct node_group_menu * init_gtk_node_group_menu(struct kemoviewer_gl_type *kemo_gl, 
                                                  GtkWidget *window,
                                                  int iflag_group, 
                                                  const char *menu_label){
    struct node_group_menu *nod_grp_gmenu = alloc_node_group_menu(iflag_group);
    
    GtkWidget *scrool_draw = init_draw_node_group_box(kemo_gl, window, nod_grp_gmenu);
    nod_grp_gmenu->node_color_vws =  init_mesh_color_menu_box(kemo_gl,
                                                              &nod_grp_gmenu->iflag_group,
                                                              SURFNOD_TOGGLE);
    
    GtkWidget *grid_color_sel = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(grid_color_sel), gtk_label_new("Node color: "),    0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_color_sel), 
                    nod_grp_gmenu->node_color_vws->color_sel_dropdown,          1, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_color_sel), 
                    nod_grp_gmenu->node_color_vws->color_pick_cell,             2, 0, 1, 1);
    
    GtkWidget *box_group_menu = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(box_group_menu), scrool_draw);
    gtk_box_append(GTK_BOX(box_group_menu), grid_color_sel);
    
    nod_grp_gmenu->nod_grp_expander = wrap_into_scroll_expansion_gtk4(menu_label, 480, 480,
                                                                      window, box_group_menu);
    return nod_grp_gmenu;
}

void set_gtk_node_group_menu(struct kemoviewer_gl_type *kemo_gl,
                             struct node_group_menu *nod_grp_gmenu){
    set_mesh_color_menu(kemo_gl, nod_grp_gmenu->iflag_group, nod_grp_gmenu->node_color_vws);
}

void dealloc_node_group_menu(struct node_group_menu *nod_grp_gmenu){
    dealloc_show_all_node_group(nod_grp_gmenu->all_nod_grp_vws);
    
    dealloc_mesh_color_menu(nod_grp_gmenu->node_color_vws);
    dealloc_kemo_sw1c_columnview(nod_grp_gmenu->node_group_vws);
    
    g_object_unref(nod_grp_gmenu->nod_grp_expander);
    free(nod_grp_gmenu);
    return;
};
