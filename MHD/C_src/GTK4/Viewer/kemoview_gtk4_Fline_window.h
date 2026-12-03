/***********************************************************************
 *  kemoview_gtk4_Fline_window.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_FLINE_WINDOW_
#define KEMOVIEW_GTK4_FLINE_WINDOW_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
// #include "kemoview_gtk4_fline_selectors.h"
// #include "kemoview_gtk4_fileselector.h"
#include "kemoview_gtk4_Fline_menu.h"
#include "kemoview_gtk4_PSF_selectors.h"
#include "kemoview_gtk4_field_selectors.h"
#include "kemoview_gtk4_evolution_menu.h"
#include "kemoview_gtk4_PSF_surf_color_sel.h"

struct fline_gtk_window_view{
    int iflag_flineBox;
    
    GtkWidget *closeButton;
    
    GtkStringList *fline_field_model;
    GtkWidget *combobox_field;
    
    GtkStringList *fline_component_model;
    GtkWidget *combobox_comp;
    
    GtkWidget *fline_frame;
    GtkWidget *flineWin;
    
    struct fieldline_gtk_menu *fline_gmenu;
};

/* prototypes */

void replace_fline_frame(struct kemoviewer_gl_type *kemo_gl,
                         struct fline_gtk_window_view *fline_win_vws,
                         struct evolution_gtk_menu *evo_gmenu);

void init_fline_window(struct kemoviewer_gl_type *kemo_gl,
                       struct fline_gtk_window_view *fline_win_vws,
                       struct evolution_gtk_menu *evo_gmenu,
                       GtkWidget *main_window);

struct fline_gtk_window_view * alloc_fline_gtk_window_view(void);
void dealloc_fline_gtk_window(struct fline_gtk_window_view *fline_win_vws);

#endif /*  KEMOVIEW_GTK4_FLINE_WINDOW_  */
