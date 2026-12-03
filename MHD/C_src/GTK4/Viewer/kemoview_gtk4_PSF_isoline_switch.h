/***********************************************************************
 *  kemoview_gtk4_PSF_isoline_switch.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_PSF_ISOLINE_SWITCH_
#define KEMOVIEW_GTK4_PSF_ISOLINE_SWITCH_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

struct psf_isoline_switches{
    GtkWidget *switch_1;
    GtkWidget *hbox_draw;
    
    GtkWidget *switch_zero;
    GtkWidget *hbox_zero;
};

/*  prototypes */

struct psf_isoline_switches * init_isoline_switches(struct kemoviewer_gl_type *kemo_gl);
void set_gtk_isoline_switches(struct kemoviewer_gl_type *kemo_gl,
                              struct psf_isoline_switches *isoline_sw);
void dealloc_psf_isoline_switches(struct psf_isoline_switches *isoline_sw);

#endif  /*  KEMOVIEW_GTK4_PSF_ISOLINE_SWITCH_  */