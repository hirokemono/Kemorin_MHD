/***********************************************************************
 *  kemoview_gtk4_image_format_selector.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_IMAGE_FORMAT_SELECTOR_
#define KEMOVIEW_GTK4_IMAGE_FORMAT_SELECTOR_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "kemoviewer_gl.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

struct image_format_menu{
    GtkWidget *image_format_button;
    GtkWidget *movie_format_button;
    
    GtkWidget *frame_image_format;
};

/*  prototypes */

struct image_format_menu * init_image_format_frame(struct kemoviewer_gl_type *kemo_gl);
void set_image_format_menu(struct kemoviewer_gl_type *kemo_gl,
                           struct image_format_menu *image_format_vws);
void dealloc_image_format_menu(struct image_format_menu *image_format_vws);

#endif  /* KEMOVIEW_GTK4_IMAGE_FORMAT_SELECTOR_ */
