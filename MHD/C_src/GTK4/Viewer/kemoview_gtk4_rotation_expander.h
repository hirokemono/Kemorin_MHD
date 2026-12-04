/***********************************************************************
 *  kemoview_gtk4_rotation_expander.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_ROTATION_EXPANDER_
#define KEMOVIEW_GTK4_ROTATION_EXPANDER_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"
#include "kemoview_gtk4_image_format_selector.h"
#include "kemoview_gtk4_rotation_menu.h"

struct rotation_gtk_menu{
    struct rotation_params_menu *rot_params_vws;
    
    GtkWidget *rotView_Button;
    GtkWidget *rotSave_Button;
    
    GtkWidget *grid_rotation_menu;
    GtkWidget *frame_rotation;
};

/*  prototypes */

struct rotation_gtk_menu * init_rotation_menu_expander(struct kemoviewer_gl_type *kemo_gl,
                                                       GtkWidget *window);
void set_rotation_menu(struct rotation_gtk_menu *rot_gmenu);
void dealloc_rotation_menu(struct rotation_gtk_menu *rot_gmenu);

#endif  /* KEMOVIEW_GTK4_ROTATION_EXPANDER_ */

