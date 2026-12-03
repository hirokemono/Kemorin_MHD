/***********************************************************************
 *  kemoview_gtk4_lighting_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_lighting_menu.h"

static struct lighting_menu * alloc_lighting_menu(void){
    struct lighting_menu *lighting_vws;
    lighting_vws = (struct lighting_menu *) malloc(sizeof(struct lighting_menu));
    if (lighting_vws == NULL) {
        printf("malloc error for lighting_menu \n");
        exit(0);
    }
    return lighting_vws;
};

static void AmbientChange_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
	float value = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
	kemoview_set_material_parameter(AMBIENT_FLAG, value,
                                    kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
	return;
}
static void DiffuseChange_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
	float value = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
	kemoview_set_material_parameter(DIFFUSE_FLAG, value,
                                    kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
	return;
}
static void SpecularChange_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
	float value = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
	kemoview_set_material_parameter(SPECULAR_FLAG, value,
                                    kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
	return;
}
static void ShinenessChange_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
	float value = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
	
	kemoview_set_material_parameter(SHINENESS_FLAG, value,
                                    kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
	return;
}

static void light_chack_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    int iflag = gtk_switch_get_state(GTK_SWITCH(switch_bar));
    kemoview_set_view_integer(LIGHTING_CHECK, iflag,
                              kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
    return;
};

struct lighting_menu * init_lighting_menu(struct kemoviewer_gl_type *kemo_gl,
                                          GtkWidget *pref_window){
    struct lighting_menu *lighting_vws = alloc_lighting_menu();
    
    lighting_vws->light_table_vws = init_light_position_list_scroll(kemo_gl, pref_window);
    
    /*  Set buttons  */
    GtkAdjustment *adj1 = gtk_adjustment_new(0.0, 0.0, 1.0, 0.01, 0.01, 0.0);
    lighting_vws->spin_ambient = gtk_spin_button_new(GTK_ADJUSTMENT(adj1),0,2);
    g_signal_connect(lighting_vws->spin_ambient, "value-changed",
                     G_CALLBACK(AmbientChange_CB), (gpointer) kemo_gl);
    
    
    GtkAdjustment *adj2 = gtk_adjustment_new(0.0, 0.0, 1.0, 0.01, 0.01, 0.0);
    lighting_vws->spin_diffuse = gtk_spin_button_new(GTK_ADJUSTMENT(adj2),0,2);
    g_signal_connect(lighting_vws->spin_diffuse, "value-changed",
                     G_CALLBACK(DiffuseChange_CB), (gpointer) kemo_gl);
    
    
    GtkAdjustment *adj3 = gtk_adjustment_new(0.0, 0.0, 1.0, 0.01, 0.01, 0.0);
    lighting_vws->spin_specular = gtk_spin_button_new(GTK_ADJUSTMENT(adj3),0,2);
    g_signal_connect(lighting_vws->spin_specular, "value-changed",
                     G_CALLBACK(SpecularChange_CB), (gpointer) kemo_gl);
    
    
    GtkAdjustment *adj4 = gtk_adjustment_new(0.0, 0.0, 100.0, 0.1, 0.1, 0.0);
    lighting_vws->spin_shineness = gtk_spin_button_new( GTK_ADJUSTMENT(adj4),0,2);
    g_signal_connect(lighting_vws->spin_shineness, "value-changed",
                     G_CALLBACK(ShinenessChange_CB), (gpointer) kemo_gl);
    
    lighting_vws->lighting_switch = gtk_switch_new();
    g_signal_connect(G_OBJECT(lighting_vws->lighting_switch), "notify::active",
                     G_CALLBACK(light_chack_switch_CB), (gpointer) kemo_gl);
    
    
    GtkWidget * hbox_ambient = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(hbox_ambient), gtk_label_new("Ambient:   "));
    gtk_box_append(GTK_BOX(hbox_ambient), lighting_vws->spin_ambient);
    
    GtkWidget * hbox_diffuse = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(hbox_diffuse), gtk_label_new("Diffuse:   "));
    gtk_box_append(GTK_BOX(hbox_diffuse), lighting_vws->spin_diffuse);
    
    GtkWidget * hbox_specular = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(hbox_specular), gtk_label_new("Specular:  "));
    gtk_box_append(GTK_BOX(hbox_specular), lighting_vws->spin_specular);
    
    GtkWidget * hbox_shine = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(hbox_shine), gtk_label_new("Shineness: "));
    gtk_box_append(GTK_BOX(hbox_shine), lighting_vws->spin_shineness);
    
    GtkWidget * hbox_check = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(hbox_check), gtk_label_new("Check light directions: "));
    gtk_box_append(GTK_BOX(hbox_check), lighting_vws->lighting_switch);
    
    GtkWidget * light_vbox = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(light_vbox), lighting_vws->light_table_vws->real3_cview_scroll);
    gtk_box_append(GTK_BOX(light_vbox), hbox_ambient);
    gtk_box_append(GTK_BOX(light_vbox), hbox_diffuse);
    gtk_box_append(GTK_BOX(light_vbox), hbox_specular);
    gtk_box_append(GTK_BOX(light_vbox), hbox_shine);
    gtk_box_append(GTK_BOX(light_vbox), hbox_check);
    
    lighting_vws->frame_lighting_menu = wrap_into_frame_gtk4("Light parameters", light_vbox);
    return  lighting_vws;
}

void set_lighting_menu(struct kemoviewer_gl_type *kemo_gl,
                       struct lighting_menu *lighting_vws){
    float current_value = 0.0;
	current_value = kemoview_get_material_parameter(kemo_gl->kemoview_data, AMBIENT_FLAG);
	gtk_spin_button_set_value(GTK_SPIN_BUTTON(lighting_vws->spin_ambient), current_value);
    
	current_value = kemoview_get_material_parameter(kemo_gl->kemoview_data, DIFFUSE_FLAG);
	gtk_spin_button_set_value(GTK_SPIN_BUTTON(lighting_vws->spin_diffuse), current_value);
    
	current_value = kemoview_get_material_parameter(kemo_gl->kemoview_data, SPECULAR_FLAG);
	gtk_spin_button_set_value(GTK_SPIN_BUTTON(lighting_vws->spin_specular), current_value);
    
	current_value = kemoview_get_material_parameter(kemo_gl->kemoview_data, SHINENESS_FLAG);
	gtk_spin_button_set_value(GTK_SPIN_BUTTON(lighting_vws->spin_shineness), current_value);
    
    int iflag = kemoview_get_view_integer(kemo_gl->kemoview_data, LIGHTING_CHECK);
    gtk_switch_set_active(GTK_SWITCH(lighting_vws->lighting_switch), (gboolean) iflag);
    
    return;
};

void dealloc_lighting_menu(struct lighting_menu *lighting_vws){
    dealloc_kemo_real3_columnview(lighting_vws->light_table_vws);
    g_object_unref(lighting_vws->lighting_switch);
    
    g_object_unref(lighting_vws->spin_ambient);
    g_object_unref(lighting_vws->spin_diffuse);
    g_object_unref(lighting_vws->spin_specular);
    g_object_unref(lighting_vws->spin_shineness);
    
    g_object_unref(lighting_vws->frame_lighting_menu);
    free(lighting_vws);
    return;
};
