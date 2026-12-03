/***********************************************************************
 *  kemoview_gtk4_PSF_isoline_params.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#ifndef KEMOVIEW_GTK4_PSF_ISOLINE_PARAMS_
#define KEMOVIEW_GTK4_PSF_ISOLINE_PARAMS_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "exp_spin_buttons_gtk4.h"
#include "kemoview_gtk4_routines.h"

struct psf_isoline_param_menu{
    struct exp_spin_views *isoline_thick_vws;
    
    GtkWidget *spin_nline;
    GtkWidget *hbox_nline;
};

/*  prototypes  */

struct psf_isoline_param_menu * init_isoline_line_params(struct kemoviewer_gl_type *kemo_gl);
void set_gtk_isoline_params_menu(struct kemoviewer_gl_type *kemo_gl,
                                 struct psf_isoline_param_menu *isoline_param_vws);
void dealloc_psf_isoline_param_menu(struct psf_isoline_param_menu *isoline_param_vws);


#endif  /*  KEMOVIEW_GTK4_PSF_ISOLINE_PARAMS_  */