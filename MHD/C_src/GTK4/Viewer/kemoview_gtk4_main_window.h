/***********************************************************************
 *  kemoview_gtk4_main_window.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_MAIN_WINDOW_
#define KEMOVIEW_GTK4_MAIN_WINDOW_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_fileselector.h"
#include "kemoview_gtk4_preference_menu.h"
#include "kemoview_gtk4_menu_button.h"
#include "kemoview_gtk4_main_menu.h"

struct kemoviewer_gtk_views{
    int id_current[1];
    
    struct submenu_windows   *submenu_vws;
    struct main_menu_views   *menu_vws;
    struct preference_window *pref_gmenu;
    
    GtkWidget *quitButton;
    GtkWidget *box_open;
    GtkWidget *box_save;
    GtkWidget *box_toplevel;
    GtkWidget *gtk_window;
};

/*  prototypes */
struct kemoviewer_gtk_views * alloc_kemoviewer_gtk_views(struct kemoviewer_type *kemoviewer_data);
void dealloc_kemoviewer_gtk_views(struct kemoviewer_gtk_views *mbot);

int open_kemoviewer_file_glfw(struct kemoviewer_gl_type *kemo_gl,
                              struct kv_string *filename, 
                              GtkWidget *main_window);

void make_gtk4_main_menu(struct kemoviewer_gl_type *kemo_gl,
                         struct kemoviewer_gtk_views *mbot);

#endif /*  KEMOVIEW_GTK4_MAIN_WINDOW_ */
