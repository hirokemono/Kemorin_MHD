/***********************************************************************
 *  kemoview_gtk4_performance_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_PERFORMANCE_MENU_
#define KEMOVIEW_GTK4_PERFORMANCE_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

struct num_threads_menu{
    GtkWidget *spin_threads;
    GtkWidget *frame_NumThread;
};

struct FPS_test_menu{
    GtkEntryBuffer *fps_entry_buf;
    GtkWidget *fpsTextBox;
    GtkWidget *fpsButton;
    
    GtkWidget *frame_FPStest;
};


/*  prototypes */


struct num_threads_menu * init_num_threads_menu(struct kemoviewer_gl_type *kemo_gl);
void set_num_threads_menu(struct kemoviewer_gl_type *kemo_gl,
                          struct num_threads_menu *num_threads_vws);
void dealloc_num_threads_menu(struct num_threads_menu *num_threads_vws);

struct FPS_test_menu * init_FPS_test_menu_frame(struct kemoviewer_gl_type *kemo_gl,
                                                GtkWidget *window);
void set_FPS_test_menu(struct kemoviewer_gl_type *kemo_gl,
                       struct FPS_test_menu *FPS_test_vws);
void dealloc_FPS_test_menu(struct FPS_test_menu *FPS_test_vws);

#endif /*  KEMOVIEW_GTK4_PERFORMANCE_MENU_  */
