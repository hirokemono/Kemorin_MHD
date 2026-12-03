/***********************************************************************
 *  kemoview_gtk4_axis_prefs_menu.c
 *  Kemoview_Cocoa
 *
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#include "kemoview_gtk4_axis_prefs_menu.h"


static struct axis_position_menu * alloc_axis_position_menu(void){
    struct axis_position_menu *axis_position_vws;
    axis_position_vws = (struct axis_position_menu *) malloc(sizeof(struct axis_position_menu));
    if (axis_position_vws == NULL) {
        printf("malloc error for axis_position_menu \n");
        exit(0);
    }
    return axis_position_vws;
};


static void axis_thickness_CB(GtkWidget *entry, gpointer user_data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) user_data;
    double current_thick;
    int current_digit;
    
    double thick_in = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
    if(thick_in < 0) return;
    
    kemoview_get_axis_thickness_w_exp(kemo_gl->kemoview_data,
                                 &current_thick, &current_digit);
    kemoview_set_axis_thickness_w_exp(thick_in, current_digit,
                                       kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
}
static void axis_digit_CB(GtkWidget *entry, gpointer user_data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) user_data;
    double current_thick;
    int current_digit;
    
    int in_digit = gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
    kemoview_get_axis_thickness_w_exp(kemo_gl->kemoview_data,
                                      &current_thick, &current_digit);
    kemoview_set_axis_thickness_w_exp(current_thick, in_digit,
                                      kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
}

struct axis_position_menu * init_axis_position_menu(struct kemoviewer_gl_type *kemo_gl){
    struct axis_position_menu *axis_position_vws = alloc_axis_position_menu();
    
    int iflag_allow_negative = 0;
    axis_position_vws->axis_thick_vws = init_exp_spin_views(kemo_gl,
                                                            iflag_allow_negative,
                                                            (void *) &kemoview_set_axis_thickness_w_exp,
                                                            (void *) &kemoview_get_axis_thickness_w_exp);
    axis_position_vws->dropdown_axispos = init_axis_position_button(kemo_gl);
    
    GtkWidget *grid_axis_pref = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(grid_axis_pref), gtk_label_new("Axis position: "),    0, 0, 2, 1);
    gtk_grid_attach(GTK_GRID(grid_axis_pref), axis_position_vws->dropdown_axispos, 3, 0, 1, 1);
    
    gtk_grid_attach(GTK_GRID(grid_axis_pref), gtk_label_new("Thickness: "), 0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_axis_pref),
                    axis_position_vws->axis_thick_vws->spin_exp_value,      1, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_axis_pref),
                    axis_position_vws->axis_thick_vws->string_power10,      2, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_axis_pref),
                    axis_position_vws->axis_thick_vws->spin_exp_digit,      3, 1, 1, 1);
    
    axis_position_vws->frame_spin_axis = wrap_into_frame_gtk4("Axis parameters", grid_axis_pref);
    return axis_position_vws;
}

void set_axis_position_menu(struct kemoviewer_gl_type *kemo_gl,
                            struct axis_position_menu *axis_position_vws){
    set_axis_position_button(kemo_gl, axis_position_vws->dropdown_axispos);
    set_exp_spin_views(kemo_gl, 
                       (void *) &kemoview_get_axis_thickness_w_exp,
                       axis_position_vws->axis_thick_vws);
    return;
}

void dealloc_axis_position_menu(struct axis_position_menu *axis_position_vws){
    dealloc_exp_spin_views(axis_position_vws->axis_thick_vws);
    
    g_object_unref(axis_position_vws->frame_spin_axis);
    g_object_unref(axis_position_vws->dropdown_axispos);
    free(axis_position_vws);
    return;
};

