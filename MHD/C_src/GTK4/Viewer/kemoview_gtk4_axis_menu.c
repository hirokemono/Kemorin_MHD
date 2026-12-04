/***********************************************************************
 *  kemoview_gtk4_axis_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_axis_menu.h"

static struct axis_menu_view * alloc_axis_menu_view(void){
    struct axis_menu_view *axis_vws;
    axis_vws = (struct axis_menu_view *) malloc(sizeof(struct axis_menu_view));
    if (axis_vws == NULL) {
        printf("malloc error for axis_menu_view \n");
        exit(0);
    }
    return axis_vws;
};

static void draw_axis_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    kemoview_set_object_property_flags(AXIS_TOGGLE, 
                                       gtk_switch_get_state(GTK_SWITCH(switch_bar)),
                                       kemo_gl->kemoview_data);
	
	draw_triple_gl(kemo_gl);
	return;
};
static void draw_coastline_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    kemoview_set_object_property_flags(COASTLINE_SWITCH, 
                                       gtk_switch_get_state(GTK_SWITCH(switch_bar)),
                                       kemo_gl->kemoview_data);
	
    draw_full_gl(kemo_gl);
	return;
};
static void draw_sph_grid_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    kemoview_set_object_property_flags(SPHEREGRID_SWITCH, 
                                       gtk_switch_get_state(GTK_SWITCH(switch_bar)),
                                       kemo_gl->kemoview_data);
	
    draw_full_gl(kemo_gl);
	return;
};
static void draw_tangent_cyl_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    kemoview_set_object_property_flags(TANGENT_CYLINDER_SWITCH, 
                                       gtk_switch_get_state(GTK_SWITCH(switch_bar)),
                                       kemo_gl->kemoview_data);
    
    draw_full_gl(kemo_gl);
    return;
};
static void coastline_radius_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    kemoview_set_coastline_radius(gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry)),
                                  kemo_gl->kemoview_data);
	
    draw_full_gl(kemo_gl);
}
static void ICB_radius_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    kemoview_set_inner_core_radius(gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry)),
                                   kemo_gl->kemoview_data);
    
    draw_full_gl(kemo_gl);
}

static void set_axis_switch(struct kemoviewer_gl_type *kemo_gl,
                            int selected,
                            GtkWidget *switch_axis){
    int iflag = kemoview_get_object_property_flags(kemo_gl->kemoview_data, selected);
    gtk_switch_set_active(GTK_SWITCH(switch_axis), iflag);
    return;
};

struct axis_menu_view * init_axis_menu_box(struct kemoviewer_gl_type *kemo_gl,
                                           GtkWidget *window){
    struct axis_menu_view *axis_vws = alloc_axis_menu_view();
    
    axis_vws->switch_axis = gtk_switch_new();
    g_signal_connect(G_OBJECT(axis_vws->switch_axis), "notify::active",
                     G_CALLBACK(draw_axis_switch_CB), (gpointer) kemo_gl);
    
    axis_vws->switch_coastline = gtk_switch_new();
    g_signal_connect(G_OBJECT(axis_vws->switch_coastline), "notify::active",
                     G_CALLBACK(draw_coastline_switch_CB), (gpointer) kemo_gl);
    
    axis_vws->switch_sph_grid = gtk_switch_new();
    g_signal_connect(G_OBJECT(axis_vws->switch_sph_grid), "notify::active",
                     G_CALLBACK(draw_sph_grid_switch_CB), (gpointer) kemo_gl);
    
    axis_vws->switch_tangent_cyl = gtk_switch_new();
    g_signal_connect(G_OBJECT(axis_vws->switch_tangent_cyl), "notify::active",
                G_CALLBACK(draw_tangent_cyl_switch_CB), (gpointer) kemo_gl);
    
    axis_vws->adj_coast_radius
        = gtk_adjustment_new(kemoview_get_coastline_radius(kemo_gl->kemoview_data),
                             0.0, 10.0, 0.02, 0.02, 0.0);
	axis_vws->spin_coast_radius = gtk_spin_button_new(GTK_ADJUSTMENT(axis_vws->adj_coast_radius), 0, 3);
	g_signal_connect(axis_vws->spin_coast_radius, "value-changed",
                     G_CALLBACK(coastline_radius_CB), (gpointer) kemo_gl);
    
    axis_vws->adj_ICB_radius
        = gtk_adjustment_new(kemoview_get_inner_core_radius(kemo_gl->kemoview_data),
                             0.0, 10.0, 0.02, 0.02, 0.0);
    axis_vws->spin_ICB_radius = gtk_spin_button_new(GTK_ADJUSTMENT(axis_vws->adj_ICB_radius), 0, 3);
    g_signal_connect(axis_vws->spin_ICB_radius, "value-changed",
                     G_CALLBACK(ICB_radius_CB), (gpointer) kemo_gl);
    
    axis_vws->grid_axis = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), gtk_label_new("Draw axis: "),        0, 0, 4, 1);
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), axis_vws->switch_axis,               4, 0, 1, 1);

    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), gtk_label_new("Draw coastline: "),   0, 1, 4, 1);
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), axis_vws->switch_coastline,          4, 1, 1, 1);
    
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), gtk_label_new("Draw sphere grid: "), 0, 2, 4, 1);
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), axis_vws->switch_sph_grid,           4, 2, 1, 1);
    
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), gtk_label_new("Radius: "),           0, 3, 1, 1);
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), axis_vws->spin_coast_radius,         1, 3, 4, 1);
    
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), gtk_label_new("Tangent cylinder: "), 0, 4, 4, 1);
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), axis_vws->switch_tangent_cyl,        4, 4, 1, 1);
    
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), gtk_label_new("ICB Radius: "),       0, 5, 1, 1);
    gtk_grid_attach(GTK_GRID(axis_vws->grid_axis), axis_vws->spin_ICB_radius,           1, 5, 4, 1);
    
    axis_vws->frame_axis = wrap_into_scroll_expansion_gtk4("Axis and grids", 240, 200,
                                                           window, axis_vws->grid_axis);
    return axis_vws;
}

void set_axis_menu_view(struct kemoviewer_gl_type *kemo_gl,
                        struct axis_menu_view *axis_vws){
    set_axis_switch(kemo_gl, AXIS_TOGGLE,             axis_vws->switch_axis);
    set_axis_switch(kemo_gl, COASTLINE_SWITCH,        axis_vws->switch_coastline);
    set_axis_switch(kemo_gl, SPHEREGRID_SWITCH,       axis_vws->switch_sph_grid);
    set_axis_switch(kemo_gl, TANGENT_CYLINDER_SWITCH, axis_vws->switch_tangent_cyl);
    
	gtk_adjustment_set_value(axis_vws->adj_coast_radius,
                             kemoview_get_coastline_radius(kemo_gl->kemoview_data));
	gtk_adjustment_set_value(axis_vws->spin_ICB_radius,
                             kemoview_get_inner_core_radius(kemo_gl->kemoview_data));
};

void delalloc_axis_menu_view(struct axis_menu_view *axis_vws){
    g_object_unref(axis_vws->frame_axis);
    g_object_unref(axis_vws->grid_axis);
    
    g_object_unref(axis_vws->adj_ICB_radius);
    g_object_unref(axis_vws->spin_ICB_radius);
    g_object_unref(axis_vws->adj_coast_radius);
    g_object_unref(axis_vws->spin_coast_radius);
    
    g_object_unref(axis_vws->switch_tangent_cyl);
    g_object_unref(axis_vws->switch_sph_grid);
    g_object_unref(axis_vws->switch_coastline);
    g_object_unref(axis_vws->switch_axis);
    free(axis_vws);
    return;
};

