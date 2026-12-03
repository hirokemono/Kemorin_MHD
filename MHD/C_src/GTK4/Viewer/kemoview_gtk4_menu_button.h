/***********************************************************************
 *  kemoview_gtk4_menu_button.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK_MENU_BUTTON_
#define KEMOVIEW_GTK_MENU_BUTTON_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_preference_menu.h"
#include "kemoview_gtk4_evolution_menu.h"
#include "kemoview_gtk4_pref_window.h"

/*  prototypes */

GtkWidget *make_gtk_menu_button(struct kemoviewer_gl_type *kemo_gl,
                                GtkWidget *main_window,
                                struct preference_window *pref_gmenu);

#endif /* KEMOVIEW_GTK_MENU_BUTTON_ */
