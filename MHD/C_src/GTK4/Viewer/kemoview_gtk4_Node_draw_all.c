/***********************************************************************
 *  kemoview_gtk4_Node_draw_all.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_Node_draw_all.h"

static struct show_all_node_menu * alloc_show_all_mesh_menu(){
    struct show_all_node_menu *show_all_node_vws;
    show_all_node_vws = (struct show_all_node_menu *) malloc(sizeof(struct show_all_node_menu));
    if (show_all_node_vws == NULL) {
        printf("malloc error for show_all_node_menu \n");
        exit(0);
    }
    return show_all_node_vws;
};

static void draw_all_node_group_CB(GtkButton *button, gpointer user_data){
    struct kemo_sw1c_columnview *draw_node_vws
            = (struct kemo_sw1c_columnview *) g_object_get_data(G_OBJECT(user_data), "node_menu");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    set_draw_all_mesh_flags(IONE, NODE_GRP_FLAG, SURFNOD_TOGGLE, kemo_gl->kemoview_data);
    update_node_group_list(kemo_gl, draw_node_vws);
    draw_full_gl(kemo_gl);
}

static void hide_all_node_group_CB(GtkButton *button, gpointer user_data)
{
    struct kemo_sw1c_columnview *draw_node_vws
            = (struct kemo_sw1c_columnview *) g_object_get_data(G_OBJECT(user_data), "node_menu");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    set_draw_all_mesh_flags(IZERO, NODE_GRP_FLAG, SURFNOD_TOGGLE, kemo_gl->kemoview_data);
    update_node_group_list(kemo_gl, draw_node_vws);
    draw_full_gl(kemo_gl);
}


struct show_all_node_menu * init_show_all_node_group(struct kemoviewer_gl_type *kemo_gl,
                                                     struct kemo_sw1c_columnview *draw_node_vws){
    struct show_all_node_menu *show_all_node_vws = alloc_show_all_mesh_menu();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "node_menu",   (gpointer) draw_node_vws);
    
    show_all_node_vws->button_draw_node = gtk_button_new_with_label("Draw");
    g_signal_connect(G_OBJECT(show_all_node_vws->button_draw_node), "clicked",
                     G_CALLBACK(draw_all_node_group_CB), (gpointer) entry_buf);
    
    show_all_node_vws->button_hide_node = gtk_button_new_with_label("Hide");
    g_signal_connect(G_OBJECT(show_all_node_vws->button_hide_node), "clicked",
                     G_CALLBACK(hide_all_node_group_CB), (gpointer) entry_buf);
    
    GtkWidget *grid_all_switch = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(grid_all_switch), gtk_label_new(" "),              0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_all_switch), gtk_label_new("Node"),           1, 0, 1, 1);
    
    gtk_grid_attach(GTK_GRID(grid_all_switch), gtk_label_new("Draw all: "),     0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_all_switch), show_all_node_vws->button_draw_node,  1, 1, 1, 1);
    
    gtk_grid_attach(GTK_GRID(grid_all_switch), gtk_label_new("Hide all: "),     0, 2, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_all_switch), show_all_node_vws->button_hide_node,  1, 2, 1, 1);
    
    show_all_node_vws->show_all_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(show_all_node_vws->show_all_box), grid_all_switch);
    return show_all_node_vws;
}

void dealloc_show_all_node_group(struct show_all_node_menu *show_all_node_vws){
    g_object_unref(show_all_node_vws->button_draw_node);
    g_object_unref(show_all_node_vws->button_hide_node);
    
    g_object_unref(show_all_node_vws->show_all_box);
    free(show_all_node_vws);
    return;
};
