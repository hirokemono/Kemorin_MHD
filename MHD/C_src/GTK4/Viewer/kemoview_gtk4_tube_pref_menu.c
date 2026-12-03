/***********************************************************************
 *  kemoview_gtk4_tube_pref_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_tube_pref_menu.h"

static struct tube_pref_menu * alloc_tube_pref_menu(void){
    struct tube_pref_menu *tube_menu_vws;
    tube_menu_vws = (struct tube_pref_menu *) malloc(sizeof(struct tube_pref_menu));
    if (tube_menu_vws == NULL) {
        printf("malloc error for tube_pref_menu \n");
        exit(0);
    }
    return tube_menu_vws;
};

static void nTubeCornerChange_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    int ivalue = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
    kemoview_set_view_integer(NUM_TUBE_CORNERS_FLAG, ivalue,
                              kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
    return;
}


struct tube_pref_menu * init_tube_pref_menu(struct kemoviewer_gl_type *kemo_gl){
    struct tube_pref_menu *tube_menu_vws = alloc_tube_pref_menu();
    
    double current_thick;
    int    current_digit;
    kemoview_get_coastline_thickness_w_exp(kemo_gl->kemoview_data,
                                           &current_thick, &current_digit);
    int ncorner = kemoview_get_view_integer(kemo_gl->kemoview_data,
                                            NUM_TUBE_CORNERS_FLAG);
    
    GtkAdjustment *adj_corner = gtk_adjustment_new(ncorner, 1, 24, 1, 1, 0.0);
    tube_menu_vws->spin_nTubeCorner = gtk_spin_button_new(adj_corner, 0, 0);
    g_signal_connect(tube_menu_vws->spin_nTubeCorner, "value-changed",
                     G_CALLBACK(nTubeCornerChange_CB), (gpointer) kemo_gl);
    
    int iflag_allow_negative = 0;
    tube_menu_vws->tube_exp_vws = init_exp_spin_views(kemo_gl, iflag_allow_negative,
                                                      (void *) &kemoview_set_coastline_thickness_w_exp,
                                                      (void *) &kemoview_get_coastline_thickness_w_exp);
    
    GtkWidget *grid_tube_param = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(grid_tube_param), gtk_label_new("# of tube corners:  "), 0, 0, 2, 1);
    gtk_grid_attach(GTK_GRID(grid_tube_param), tube_menu_vws->spin_nTubeCorner,       3, 0, 1, 1);
    
    gtk_grid_attach(GTK_GRID(grid_tube_param), gtk_label_new("Thickness: "), 0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_tube_param),
                    tube_menu_vws->tube_exp_vws->spin_exp_value,             1, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_tube_param),
                    tube_menu_vws->tube_exp_vws->string_power10,             2, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_tube_param),
                    tube_menu_vws->tube_exp_vws->spin_exp_digit,             3, 1, 1, 1);
    
    tube_menu_vws->frame_tube_pref = wrap_into_frame_gtk4("Tube parameters", grid_tube_param);
    return tube_menu_vws;
};

void set_tube_pref_menu(struct kemoviewer_gl_type *kemo_gl,
                        struct tube_pref_menu *tube_menu_vws){
    int ncorner = kemoview_get_view_integer(kemo_gl->kemoview_data,
                                            NUM_TUBE_CORNERS_FLAG);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(tube_menu_vws->spin_nTubeCorner),
                              (double) ncorner);
    
    set_exp_spin_views(kemo_gl, 
                       (void *) &kemoview_get_coastline_thickness_w_exp,
                       tube_menu_vws->tube_exp_vws);
}

void dealloc_tube_pref_menu(struct tube_pref_menu *tube_menu_vws){
    dealloc_exp_spin_views(tube_menu_vws->tube_exp_vws);
    
    g_object_unref(tube_menu_vws->spin_nTubeCorner);
    g_object_unref(tube_menu_vws->frame_tube_pref);
    free(tube_menu_vws);
    return;
};
