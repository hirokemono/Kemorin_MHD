/***********************************************************************
 *  kemoview_gtk4_preference_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_PREFERENCE_MENU_
#define KEMOVIEW_GTK4_PREFERENCE_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "calypso_GTK4.h"
#include "columnview_real3_gtk4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_colorsel.h"
#include "kemoview_gtk4_shading_mode_menu.h"
#include "kemoview_gtk4_tube_pref_menu.h"
#include "kemoview_gtk4_coast_prefs_menu.h"
#include "kemoview_gtk4_axis_prefs_menu.h"
#include "kemoview_gtk4_performance_menu.h"
#include "kemoview_gtk4_image_format_selector.h"
#include "kemoview_gtk4_lighting_menu.h"

#include "view_modifier_glfw.h"

struct background_color_menu{
    GtkColorDialog *bg_color_dialog;
    GtkWidget *bg_color_button;
    GtkWidget *frame_background;
};

struct preference_view{
    struct lighting_menu         *lighting_vws;
    struct axis_position_menu    *axis_position_vws;
    struct shading_views         *shading_vws;
    struct tube_pref_menu        *tube_menu_vws;
    struct coastline_pref_menu   *coastline_vws;
    struct image_format_menu     *image_format_vws;
    struct background_color_menu *bg_color_vws;
    
    struct num_threads_menu   *num_threads_vws;
    struct FPS_test_menu      *FPS_test_vws;
    
    GtkWidget *scroll_pref;
};

/*  prototypes */
struct preference_view * init_preference_scrollbox(struct kemoviewer_gl_type *kemo_gl,
                                                   GtkWidget *pref_window, GtkWidget *window);
void set_preference_vbox(struct kemoviewer_gl_type *kemo_gl,
                         struct preference_view *pref_vws);
void dealloc_preference_view(struct preference_view *pref_vws);

#endif   /*  KEMOVIEW_GTK4_PREFERENCE_MENU_  */
