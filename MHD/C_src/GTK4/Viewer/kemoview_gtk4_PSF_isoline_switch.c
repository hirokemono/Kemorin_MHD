/***********************************************************************
 *  kemoview_gtk4_PSF_isoline_switch.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_PSF_isoline_switch.h"

static struct psf_isoline_switches * alloc_psf_isoline_switches(void){
    struct psf_isoline_switches *isoline_sw;
	isoline_sw = (struct psf_isoline_switches *) malloc(sizeof(struct psf_isoline_switches));
    if(isoline_sw == NULL){
        printf("malloc error for psf_isoline_switches\n");
        exit(0);
    }
    return isoline_sw;
};

static void psf_grid_switch_CB(GObject *switch_1, GParamSpec *pspec, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    int iflag = gtk_switch_get_state(GTK_SWITCH(switch_1));
    kemoview_set_PSF_draw_flags(iflag, PSFGRID_TOGGLE, kemo_gl->kemoview_data);
    
    draw_full_gl(kemo_gl);
	return;
};

static void psf_zero_switch_CB(GObject *switch_1, GParamSpec *pspec, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    int iflag = gtk_switch_get_state(GTK_SWITCH(switch_1));
    kemoview_set_PSF_draw_flags(iflag, ZEROGRID_TOGGLE, kemo_gl->kemoview_data);
    
    draw_full_gl(kemo_gl);
    return;
};



struct psf_isoline_switches * init_isoline_switches(struct kemoviewer_gl_type *kemo_gl){
    struct psf_isoline_switches *isoline_sw = alloc_psf_isoline_switches();
    int iflag;
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl",  (gpointer) kemo_gl);
    
	isoline_sw->switch_1 = gtk_switch_new();
    iflag = kemoview_get_PSF_draw_flags(kemo_gl->kemoview_data, PSFGRID_TOGGLE);
    gtk_switch_set_state(GTK_SWITCH(isoline_sw->switch_1), iflag);
    gtk_switch_set_active(GTK_SWITCH(isoline_sw->switch_1), FALSE);
    g_signal_connect(G_OBJECT(isoline_sw->switch_1), "notify::active",
                     G_CALLBACK(psf_grid_switch_CB), (gpointer) entry_buf);
    
    isoline_sw->switch_zero = gtk_switch_new();
    iflag = kemoview_get_PSF_draw_flags(kemo_gl->kemoview_data, ZEROGRID_TOGGLE);
    gtk_switch_set_state(GTK_SWITCH(isoline_sw->switch_zero), iflag);
	gtk_switch_set_active(GTK_SWITCH(isoline_sw->switch_zero), FALSE);
    g_signal_connect(G_OBJECT(isoline_sw->switch_zero), "notify::active",
                     G_CALLBACK(psf_zero_switch_CB), (gpointer) entry_buf);
    
    isoline_sw->hbox_draw = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(isoline_sw->hbox_draw), gtk_label_new("Draw isolines: "));
    gtk_box_append(GTK_BOX(isoline_sw->hbox_draw), isoline_sw->switch_1);
    
    isoline_sw->hbox_zero = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(isoline_sw->hbox_zero), gtk_label_new("Draw zero line: "));
    gtk_box_append(GTK_BOX(isoline_sw->hbox_zero), isoline_sw->switch_zero);
    
    set_gtk_isoline_switches(kemo_gl, isoline_sw);
    return isoline_sw;
}

void set_gtk_isoline_switches(struct kemoviewer_gl_type *kemo_gl,
                              struct psf_isoline_switches *isoline_sw){
    if(kemoview_get_PSF_draw_flags(kemo_gl->kemoview_data, PSFGRID_TOGGLE) == 0){
        gtk_switch_set_active(GTK_SWITCH(isoline_sw->switch_1), FALSE);
    } else {
        gtk_switch_set_active(GTK_SWITCH(isoline_sw->switch_1), TRUE);
    };
    if(kemoview_get_PSF_draw_flags(kemo_gl->kemoview_data, ZEROGRID_TOGGLE) == 0){
        gtk_switch_set_active(GTK_SWITCH(isoline_sw->switch_zero), FALSE);
    } else {
        gtk_switch_set_active(GTK_SWITCH(isoline_sw->switch_zero), TRUE);
    };
    return;
};

void dealloc_psf_isoline_switches(struct psf_isoline_switches *isoline_sw){
    g_object_unref(isoline_sw->switch_1);
    g_object_unref(isoline_sw->hbox_draw);
    g_object_unref(isoline_sw->switch_zero);
    g_object_unref(isoline_sw->hbox_zero);
    free(isoline_sw);
    return;
};

