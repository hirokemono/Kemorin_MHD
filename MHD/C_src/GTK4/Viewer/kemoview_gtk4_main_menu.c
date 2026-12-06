/***********************************************************************
 *  kemoview_gtk4_main_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_main_menu.h"


struct main_menu_views * alloc_main_menu_views(void){
    struct main_menu_views *menu_vws;
    menu_vws = (struct main_menu_views *) malloc(sizeof(struct main_menu_views));
    if (menu_vws == NULL) {
        printf("malloc error for main_menu_views\n");
        exit(0);
    }
    return menu_vws;
};

void dealloc_main_menu_views(struct main_menu_views *menu_vws){
    dealloc_viewmode_button_menu(menu_vws->viewmode_vws);
    dealloc_quilt_gtk_menu(menu_vws->quilt_gmenu);
    dealloc_evolution_gtk_menu(menu_vws->evo_gmenu);
    dealloc_rotation_menu(menu_vws->rot_gmenu);
    dealloc_viewmat_widgets(menu_vws->view_menu);
    delalloc_axis_menu_view(menu_vws->axis_vws);
    
    
    g_object_unref(menu_vws->box_main_menu);
    free(menu_vws);
    return;
};

struct main_menu_views * make_gtk4_main_menu_box(struct kemoviewer_gl_type *kemo_gl,
                                                 GtkWidget *main_window){
    struct main_menu_views *menu_vws = alloc_main_menu_views();
    
    menu_vws->axis_vws =       init_axis_menu_box(kemo_gl, main_window);
    menu_vws->rot_gmenu =      init_rotation_menu_expander(kemo_gl, main_window);
    menu_vws->evo_gmenu =      init_evolution_menu_expander(kemo_gl, main_window);
    menu_vws->view_menu =      init_viewmatrix_menu_expander(kemo_gl, main_window);
    menu_vws->quilt_gmenu =    init_quilt_menu_expander(kemo_gl,
                                                        menu_vws->view_menu,
                                                        main_window);
    menu_vws->viewmode_vws =   init_viewmode_button_menu(kemo_gl,
                                                         menu_vws->view_menu);
    
    menu_vws->box_main_menu = gtk_box_new(GTK_ORIENTATION_VERTICAL, 5);
    gtk_box_append(GTK_BOX(menu_vws->box_main_menu), menu_vws->viewmode_vws->box_viewmode);
    gtk_box_append(GTK_BOX(menu_vws->box_main_menu), menu_vws->axis_vws->frame_axis);
    gtk_box_append(GTK_BOX(menu_vws->box_main_menu), menu_vws->rot_gmenu->frame_rotation);
    gtk_box_append(GTK_BOX(menu_vws->box_main_menu), menu_vws->evo_gmenu->scroll_evo_menu);
    gtk_box_append(GTK_BOX(menu_vws->box_main_menu), menu_vws->quilt_gmenu->frame_quilt);
    gtk_box_append(GTK_BOX(menu_vws->box_main_menu), menu_vws->view_menu->frame_view);
    return menu_vws;
}


void set_gtk4_main_menu_box(struct kemoviewer_gl_type *kemo_gl,
                            struct main_menu_views *menu_vws,
                            GtkWidget *main_window){
    set_rotation_menu(menu_vws->rot_gmenu);
    set_axis_menu_view(kemo_gl, menu_vws->axis_vws);
    set_viewmatrix_value(kemo_gl->kemoview_data, menu_vws->view_menu, main_window);
    set_quilt_gtk_menu(kemo_gl, menu_vws->view_menu, menu_vws->quilt_gmenu);
    set_current_viewmode_menu(kemo_gl, menu_vws->viewmode_vws);
    set_evolution_gtk_menu(kemo_gl, menu_vws->evo_gmenu);
    return;
}
