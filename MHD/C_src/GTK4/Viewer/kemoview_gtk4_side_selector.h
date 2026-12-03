/***********************************************************************
 *  kemoview_gtk4_side_selector.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_SIDE_SELECTOR_
#define KEMOVIEW_GTK4_SIDE_SELECTOR_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

struct shading_side_menu{
    GtkWidget *shading_side_button;
    GtkWidget *box_shading_side;
};

/* protytypes */

struct shading_side_menu * init_shading_side_menu(struct kemoviewer_gl_type *kemo_gl);

void set_shading_side_menu(struct kemoviewer_gl_type *kemo_gl,
                           struct shading_side_menu *shading_mode_button);
void dealloc_shading_side_menu(struct shading_side_menu *shading_side_vws);

#endif /* KEMOVIEW_GTK4_SIDE_SELECTOR_*/
