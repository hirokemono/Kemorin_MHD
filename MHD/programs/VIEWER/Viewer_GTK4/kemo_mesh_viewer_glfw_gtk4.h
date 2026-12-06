/***********************************************************************
 *  kemo_mesh_viewer_glfw_gtk4.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMO_MESH_VIEWER_GLFW_GTK4_
#define KEMO_MESH_VIEWER_GLFW_GTK4_


#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_main_menu.h"
#include "kemoview_gtk4_main_window.h"
#include "kemoview_gtk4_fileselector.h"

/* prototypes */

int draw_mesh_kemo(int argc, char *argv[]);

#endif /* KEMO_MESH_VIEWER_GLFW_GTK4_ */
