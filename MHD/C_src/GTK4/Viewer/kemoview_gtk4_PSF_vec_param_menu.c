/***********************************************************************
 *  kemoview_gtk4_PSF_vec_param_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_PSF_vec_param_menu.h"

static struct psf_vector_param_views * allc_psf_vector_gtk_menu(void){
    struct psf_vector_param_views *psf_vec_vws;
    psf_vec_vws =  (struct psf_vector_param_views *) malloc(sizeof(struct psf_vector_param_views));
    if (psf_vec_vws == NULL) {
        printf("malloc error for psf_vector_param_views\n");
        exit(0);
    }
    return psf_vec_vws;
}

struct psf_vector_param_views * init_psf_vector_param_menus(struct kemoviewer_gl_type *kemo_gl){
    struct psf_vector_param_views *psf_vec_vws = allc_psf_vector_gtk_menu();
    
    int iflag_allow_negative = 0;
    psf_vec_vws->psf_ref_vector_vws
            = init_exp_spin_views(kemo_gl, iflag_allow_negative, 
                                  (void *) &kemoview_set_PSF_ref_vector_w_exp,
                                  (void *) &kemoview_get_PSF_ref_vector_w_exp);
    psf_vec_vws->psf_vec_thick_vws 
            = init_exp_spin_views(kemo_gl, iflag_allow_negative, 
                                  (void *) &kemoview_set_PSF_vector_thick_w_exp,
                                  (void *) &kemoview_get_PSF_vector_thick_w_exp);
    psf_vec_vws->vec_increment_vws
            =  init_exp_spin_views(kemo_gl, iflag_allow_negative, 
                                  (void *) &kemoview_set_PSF_vec_increment_w_exp,
                                  (void *) &kemoview_get_PSF_vec_increment_w_exp);
    
    psf_vec_vws->grid_ref_vect = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    gtk_label_new("Reference: "),                    0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->psf_ref_vector_vws->spin_exp_value, 1, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->psf_ref_vector_vws->string_power10, 2, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->psf_ref_vector_vws->spin_exp_digit, 3, 0, 1, 1);
    
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    gtk_label_new("Arrow width: "),                  0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->psf_vec_thick_vws->spin_exp_value,  1, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->psf_vec_thick_vws->string_power10,  2, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->psf_vec_thick_vws->spin_exp_digit,  3, 1, 1, 1);
    
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    gtk_label_new("Increment: "),                    0, 2, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->vec_increment_vws->spin_exp_value,  1, 2, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->vec_increment_vws->string_power10,  2, 2, 1, 1);
    gtk_grid_attach(GTK_GRID(psf_vec_vws->grid_ref_vect), 
                    psf_vec_vws->vec_increment_vws->spin_exp_digit,  3, 2, 1, 1);
    return psf_vec_vws;
}

void set_psf_vector_param_menus(struct kemoviewer_gl_type *kemo_gl,
                                struct psf_vector_param_views *psf_vec_vws){
    set_exp_spin_views(kemo_gl, 
                       (void *) &kemoview_get_PSF_ref_vector_w_exp,
                       psf_vec_vws->psf_ref_vector_vws);
    set_exp_spin_views(kemo_gl, 
                       (void *) &kemoview_get_PSF_vector_thick_w_exp,
                       psf_vec_vws->psf_vec_thick_vws);
    set_exp_spin_views(kemo_gl, 
                       (void *) &kemoview_get_PSF_vec_increment_w_exp,
                       psf_vec_vws->vec_increment_vws);
	return;
};

void deallc_psf_vector_param_views(struct psf_vector_param_views *psf_vec_vws){
    dealloc_exp_spin_views(psf_vec_vws->psf_ref_vector_vws);
    dealloc_exp_spin_views(psf_vec_vws->psf_vec_thick_vws);
    dealloc_exp_spin_views(psf_vec_vws->vec_increment_vws);
    
    g_object_unref(psf_vec_vws->grid_ref_vect);
    free(psf_vec_vws);
    return;
}
