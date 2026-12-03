/***********************************************************************
 *  kemoview_gtk4_axis_posi_sel.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_AXIS_POSI_SEL_
#define KEMOVIEW_GTK4_AXIS_POSI_SEL_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

/* protytypes */

GtkWidget * init_axis_position_button(struct kemoviewer_gl_type *kemo_gl);
void set_axis_position_button(struct kemoviewer_gl_type *kemo_gl,
                              GtkWidget *axis_position_button);

#endif /* KEMOVIEW_GTK4_AXIS_POSI_SEL_*/
