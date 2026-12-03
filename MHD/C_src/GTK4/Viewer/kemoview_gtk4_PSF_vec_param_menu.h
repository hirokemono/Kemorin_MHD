/***********************************************************************
 *  kemoview_gtk4_PSF_vec_param_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_PSF_VEC_PARAM_MENU_
#define KEMOVIEW_GTK4_PSF_VEC_PARAM_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer_gl.h"
#include "m_kemoviewer_data.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"
#include "exp_spin_buttons_gtk4.h"

struct psf_vector_param_views{
    struct exp_spin_views *psf_vec_thick_vws;
    struct exp_spin_views *psf_ref_vector_vws;
    struct exp_spin_views *vec_increment_vws;
    
    GtkWidget *grid_ref_vect;
};


/*  prototypes */

void set_psf_vector_param_menus(struct kemoviewer_gl_type *kemo_gl,
                                struct psf_vector_param_views *psf_vec_vws);
struct psf_vector_param_views * init_psf_vector_param_menus(struct kemoviewer_gl_type *kemo_gl);
void deallc_psf_vector_param_views(struct psf_vector_param_views *psf_vec_vws);

#endif  /*  KEMOVIEW_GTK4_PSF_VEC_PARAM_MENU_  */
