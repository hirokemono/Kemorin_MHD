/***********************************************************************
 *  exp_spin_buttons_gtk4.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/
#ifndef EXP_SPIN_BUTTONS_GTK4_
#define EXP_SPIN_BUTTONS_GTK4_

#include <math.h>

#include "kemoviewer_gl.h"
#include "kemoviewer.h"

#include "view_modifier_glfw.h"

#include "calypso_GTK4.h"

struct exp_spin_views{
    GtkWidget *spin_exp_value;
    GtkWidget *spin_exp_digit;
    GtkAdjustment *adjust_value;
    GtkAdjustment *adjust_digit;
    GtkEntryBuffer *spin_exp_buf;
    
    GtkWidget *string_power10;
};

struct one_exp_spin_menu{
    struct exp_spin_views *exp_spin_vws;
    
    GtkWidget *title_exp_menu;
    GtkWidget *box_exp_menu;
};

/*  prototypes  */

struct exp_spin_views * init_exp_spin_views(struct kemoviewer_gl_type *kemo_gl,
                                            int iflag_allow_negative,
                                            void *(*kemoview_set_exp)(double  value, int  i_digit,
                                                                      struct kemoviewer_type *kemoviewer),
                                            void *(*kemoview_get_exp)(struct kemoviewer_type *kemoviewer,
                                                                      double *value, int *i_digit));
void set_exp_spin_views(struct kemoviewer_gl_type *kemo_gl,
                        void *(*kemoview_get_exp)(struct kemoviewer_type *kemoviewer,
                                                  double *value, int *i_digit),
                        struct exp_spin_views *exp_spin_vws);
void dealloc_exp_spin_views(struct exp_spin_views *exp_spin_vws);

struct one_exp_spin_menu * init_one_exp_spin_menu(struct kemoviewer_gl_type *kemo_gl,
                                                  const char *title,
                                                  int iflag_allow_negative,
                                                  void *(*set_exp_func)(double  value, int  i_digit,
                                                                        struct kemoviewer_type *kemoviewer),
                                                  void *(*get_exp_func)(struct kemoviewer_type *kemoviewer,
                                                                        double *value, int *i_digit));
void set_one_exp_spin_menu(struct kemoviewer_gl_type *kemo_gl,
                           void *(*get_exp_func)(struct kemoviewer_type *kemoviewer,
                                                 double *value, int *i_digit),
                           struct one_exp_spin_menu *one_exp_spin_vws);
void dealloc_one_exp_spin_menu(struct one_exp_spin_menu *one_exp_spin_vws);

#endif  /*  EXP_SPIN_BUTTONS_GTK4_  */
