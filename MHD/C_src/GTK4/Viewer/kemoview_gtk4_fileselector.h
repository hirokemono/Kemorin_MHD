/***********************************************************************
 *  kemoview_gtk4_fileselector.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_FILESELECTOR_
#define KEMOVIEW_GTK4_FILESELECTOR_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_views.h"

#include "kemoview_gtk4_evolution_menu.h"
#include "kemoview_gtk4_PSF_window.h"
#include "kemoview_gtk4_Fline_window.h"
#include "kemoview_gtk4_Tracer_window.h"
#include "kemoview_gtk4_Mesh_window.h"


/*  prototypes */
/* Routines for inout from console */
void open_window_for_opened_file(int iflag_datatype,
                                 struct kemoviewer_gl_type *kemo_gl,
                                 struct submenu_windows *submenu_vws,
                                 struct evolution_gtk_menu *evo_gmenu,
                                 GtkWidget *main_window);


void kemoview_gtk4_read_file_select(struct kemoviewer_gl_type *kemo_gl,
                                    struct submenu_windows *submenu_vws,
                                    struct evolution_gtk_menu *evo_gmenu,
                                    GtkWidget *main_window,
                                    GtkEntryBuffer *full_path_buf);
void kemoview_gtk4_save_image_select(struct kemoviewer_gl_type *kemo_gl,
                                     GtkWidget *window);

#endif /* KEMOVIEW_GTK4_FILESELECTOR_ */
