/***********************************************************************
 *  kemoview_gtk4_rotation_menu.h
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/
#ifndef KEMOVIEW_GTK4_ROTATION_MENU_
#define KEMOVIEW_GTK4_ROTATION_MENU_

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kemoviewer.h"
#include "calypso_GTK4.h"
#include "kemoview_gtk4_routines.h"

struct rotation_params_menu{
    int id_fmt_rot;
    
    int i_FPS;
    int inc_deg;
    int iaxis_rot;
    
    GtkStringList *rot_axis_model;
    GtkWidget     *rot_axis_button;

    GtkAdjustment *adj_rot_increment;
    GtkWidget     *spin_rot_increment;

    GtkAdjustment *adj_rot_FPS;
    GtkWidget     *spin_rot_FPS;
    
    GtkWidget *rotView_Button;
    GtkWidget *rotSave_Button;
};


/*  prototypes */

struct rotation_params_menu * init_rotation_parameter_menu(void);
void set_rotation_parameters_menu(struct rotation_params_menu *rot_gmenu);
void dealloc_rotation_parameter_menu(struct rotation_params_menu *rot_gmenu);

#endif  /* KEMOVIEW_GTK4_ROTATION_MENU_ */
