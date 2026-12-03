/***********************************************************************
 *  kemoview_gtk4_shading_mode_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/
#include "kemoview_gtk4_shading_mode_menu.h"

struct shading_views * alloc_shading_mode_menu_frame(void){
    struct shading_views *shading_vws;
    shading_vws = (struct shading_views *) malloc(sizeof(struct shading_views));
    if (shading_vws == NULL) {
        printf("malloc error for shading_views \n");
        exit(0);
    }
    return shading_vws;
}

struct shading_views * init_shading_mode_frame(struct kemoviewer_gl_type *kemo_gl){
    struct shading_views *shading_vws = alloc_shading_mode_menu_frame();
    
    shading_vws->shading_mode_vws = init_shading_mode_button(kemo_gl);
    shading_vws->shading_side_vws = init_shading_side_menu(kemo_gl);
    
    GtkWidget *vbox_shading = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(vbox_shading), shading_vws->shading_mode_vws->box_shading_mode);
    gtk_box_append(GTK_BOX(vbox_shading), shading_vws->shading_side_vws->box_shading_side);
    
    shading_vws->frame_shading_vws = wrap_into_frame_gtk4("Shading parameters", vbox_shading);
    return shading_vws;
};

void set_shading_mode_view_frame(struct kemoviewer_gl_type *kemo_gl,
                                 struct shading_views *shading_vws){
    set_shading_mode_button(kemo_gl, shading_vws->shading_mode_vws);
    set_shading_side_menu(kemo_gl, shading_vws->shading_side_vws);
    return;
};

void dealloc_shading_mode_views(struct shading_views *shading_vws){
    dealloc_shading_mode_menu(shading_vws->shading_mode_vws);
    dealloc_shading_side_menu(shading_vws->shading_side_vws);
    
    g_object_unref(shading_vws->frame_shading_vws);
    free(shading_vws);
    return;
}
