/***********************************************************************
 *  kemoview_gtk4_PSF_isoline_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_PSF_isoline_menu.h"

static struct psf_isoline_gtk_menu * alloc_psf_isoline_menu(void){
    struct psf_isoline_gtk_menu *psf_isoline_menu;
	psf_isoline_menu = (struct psf_isoline_gtk_menu *) malloc(sizeof(struct psf_isoline_gtk_menu));
    if(psf_isoline_menu == NULL) {
        printf("malloc error for psf_isoline_gtk_menu\n");
        exit(0);
    }
    return psf_isoline_menu;
};



struct psf_isoline_gtk_menu * init_isoline_menu_expander(struct kemoviewer_gl_type *kemo_gl,
                                                         GtkWidget *window){
    struct psf_isoline_gtk_menu *psf_isoline_menu = alloc_psf_isoline_menu();
    psf_isoline_menu->isoline_sw =        init_isoline_switches(kemo_gl);
    psf_isoline_menu->isoline_param_vws = init_isoline_line_params(kemo_gl);
    psf_isoline_menu->isoline_color_vws = init_isoline_color_views(kemo_gl);
    
    GtkWidget *isoline_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 5);
    gtk_box_append(GTK_BOX(isoline_box), psf_isoline_menu->isoline_sw->hbox_draw);
    gtk_box_append(GTK_BOX(isoline_box), psf_isoline_menu->isoline_sw->hbox_zero);
    gtk_box_append(GTK_BOX(isoline_box), psf_isoline_menu->isoline_color_vws->hbox_color);
    gtk_box_append(GTK_BOX(isoline_box), psf_isoline_menu->isoline_param_vws->hbox_nline);
    
    psf_isoline_menu->expander_iso = wrap_into_scroll_expansion_gtk4("Isolines", 360, 220,
                                                                     window, isoline_box);
    return psf_isoline_menu;
}

void set_gtk_isoline_menu_values(struct kemoviewer_gl_type *kemo_gl,
                                 struct psf_isoline_gtk_menu *psf_isoline_menu){
    set_gtk_isoline_switches(kemo_gl,    psf_isoline_menu->isoline_sw);
    set_gtk_isoline_params_menu(kemo_gl, psf_isoline_menu->isoline_param_vws);
    set_isoline_color_views(kemo_gl, psf_isoline_menu->isoline_color_vws);
};


void dealloc_psf_isoline_menu(struct psf_isoline_gtk_menu *psf_isoline_menu){
    dealloc_psf_isoline_switches(psf_isoline_menu->isoline_sw);
    dealloc_psf_isoline_param_menu(psf_isoline_menu->isoline_param_vws);
    dealloc_isoline_color_views(psf_isoline_menu->isoline_color_vws);
    g_object_unref(psf_isoline_menu->expander_iso);
    free(psf_isoline_menu);
    return;
}
