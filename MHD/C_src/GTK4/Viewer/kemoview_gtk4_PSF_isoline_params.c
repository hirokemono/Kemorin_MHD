/***********************************************************************
 *  kemoview_gtk4_PSF_isoline_params.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_PSF_isoline_params.h"

static struct psf_isoline_param_menu * alloc_psf_isoline_param_menu(void){
    struct psf_isoline_param_menu *isoline_param_vws;
	isoline_param_vws = (struct psf_isoline_param_menu *) malloc(sizeof(struct psf_isoline_param_menu));
    if(isoline_param_vws == NULL){
        printf("malloc error for psf_isoline_param_menu\n");
        exit(0);
    }
    return isoline_param_vws;
};

static void set_nline_CB(GtkWidget *entry, gpointer user_data)
{
    struct kemoviewer_gl_type *kemo_gl = ( struct kemoviewer_gl_type *) user_data;
	int gtk_intvalue = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
	kemoview_set_PSF_color_param(ISET_NLINE, gtk_intvalue, kemo_gl->kemoview_data);
	
    draw_full_gl(kemo_gl);
	return;
}

struct psf_isoline_param_menu * init_isoline_line_params(struct kemoviewer_gl_type *kemo_gl){
    struct psf_isoline_param_menu *isoline_param_vws = alloc_psf_isoline_param_menu();
    
    int iflag_allow_negative = 0;
    isoline_param_vws->isoline_thick_vws
            = init_exp_spin_views(kemo_gl, iflag_allow_negative,
                                  (void *) &kemoview_set_PSF_line_width_w_exp,
                                  (void *) &kemoview_get_PSF_line_width_w_exp);
    
    GtkAdjustment *adj_nline = gtk_adjustment_new (10, 0, 200, 1, 1, 0.0);
	isoline_param_vws->spin_nline = gtk_spin_button_new(GTK_ADJUSTMENT(adj_nline), 0, 0);
	g_signal_connect(isoline_param_vws->spin_nline, "value-changed",
                     G_CALLBACK(set_nline_CB), (gpointer) kemo_gl);
	
    isoline_param_vws->hbox_nline = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(isoline_param_vws->hbox_nline),
                    gtk_label_new("Num. of lines: "),                     0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(isoline_param_vws->hbox_nline), 
                    isoline_param_vws->spin_nline,                        2, 0, 2, 1);
	
    gtk_grid_attach(GTK_GRID(isoline_param_vws->hbox_nline),
                    gtk_label_new("Line Width: "),                        0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(isoline_param_vws->hbox_nline),
                    isoline_param_vws->isoline_thick_vws->spin_exp_value, 1, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(isoline_param_vws->hbox_nline),
                    isoline_param_vws->isoline_thick_vws->string_power10, 2, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(isoline_param_vws->hbox_nline),
                    isoline_param_vws->isoline_thick_vws->spin_exp_digit, 3, 1, 1, 1);
    
    return isoline_param_vws;
}

void set_gtk_isoline_params_menu(struct kemoviewer_gl_type *kemo_gl,
                                 struct psf_isoline_param_menu *isoline_param_vws){
    int current_nline = kemoview_get_PSF_color_param(kemo_gl->kemoview_data, ISET_NLINE);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(isoline_param_vws->spin_nline), (double) current_nline);
    
    set_exp_spin_views(kemo_gl, (void *) &kemoview_get_PSF_line_width_w_exp, 
                       isoline_param_vws->isoline_thick_vws);
    return;
};

void dealloc_psf_isoline_param_menu(struct psf_isoline_param_menu *isoline_param_vws){
    dealloc_exp_spin_views(isoline_param_vws->isoline_thick_vws);
    g_object_unref(isoline_param_vws->spin_nline);
    g_object_unref(isoline_param_vws->hbox_nline);
    free(isoline_param_vws);
    return;
};
