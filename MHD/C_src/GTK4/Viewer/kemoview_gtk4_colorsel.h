/***********************************************************************
 *  kemoview_gtk4_colorsel.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_COLORSEL_
#define KEMOVIEW_GTK4_COLORSEL_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "calypso_GTK4.h"

/*  prototypes */

void set_color_to_GTK(float color[4], GdkRGBA *gcolor);
void set_RGB_to_GTK(float color[4], GdkRGBA *gcolor);
void set_RGB_from_GTK(const GdkRGBA *gcolor, float color[4]);


int kemoview_gtk_colorsel_CB(GtkWindow *parent_win, float color[4]);

#endif  /*  KEMOVIEW_GTK4_COLORSEL_  */
