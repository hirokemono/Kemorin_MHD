/***********************************************************************
 *  kemoview_gtk4_rotation_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_rotation_menu.h"

const char * const hd_Xaxis =  "X-axis";     //  X_AXIS
const char * const hd_Yaxis =  "Y-axis";     //  Y_AXIS
const char * const hd_Zaxis =  "Z-axis";     //  Z_AXIS

const char * const axis_list[] = {hd_Xaxis,
                                  hd_Yaxis,
                                  hd_Zaxis,
                                  NULL};


static struct rotation_params_menu * alloc_rotation_parameters_menu(void){
    struct rotation_params_menu *rot_params_vws;
    rot_params_vws = (struct rotation_params_menu *) malloc(sizeof(struct rotation_params_menu));
    if (rot_params_vws == NULL) {
        printf("malloc error for rotation_params_menu \n");
        exit(0);
    }
    
    rot_params_vws->id_fmt_rot = 0;
    rot_params_vws->inc_deg = 2;
    rot_params_vws->iaxis_rot = Z_AXIS;
    
    rot_params_vws->i_FPS = 30;
    return rot_params_vws;
};

/*    Buttons to set rotation direction  */
static void init_rotation_axis_dropdown(int iaxis_rot,
                                        GtkWidget *rot_axis_button){
    if       (iaxis_rot == Z_AXIS){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(rot_axis_button), 2);
    }else if(iaxis_rot == Y_AXIS){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(rot_axis_button), 1);
    }else{
        gtk_drop_down_set_selected(GTK_DROP_DOWN(rot_axis_button), 0);
    };
    return;
}

static int find_selected_rotation_axis(const char *text){
    int index_mode = -100;
    if     (kemoview_compare_string((int) strlen(text), text, hd_Xaxis) > 0){index_mode = X_AXIS;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_Yaxis) > 0){index_mode = Y_AXIS;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_Zaxis) > 0){index_mode = Z_AXIS;}
    else {index_mode = Z_AXIS;};
    return index_mode;
}


static void selected_rot_axis_CB(GtkDropDown *dropdown,
                                 GParamSpec *pspec,
                                 gpointer user_data){
    struct rotation_params_menu *rot_params_vws = (struct rotation_params_menu *) user_data;
/* The dropdown model returns a GtkStringObject when created from strings */
    GtkStringObject *selected_item = GTK_STRING_OBJECT(gtk_drop_down_get_selected_item(dropdown));
    
    if(selected_item == NULL) return;
    const char *text = gtk_string_object_get_string(selected_item);
    rot_params_vws->iaxis_rot = find_selected_rotation_axis(text);
    return;
}

/*    box to set rotation increment   */
static void rotation_increment_CB(GtkWidget *entry, gpointer user_data){
    struct rotation_params_menu *rot_params_vws = (struct rotation_params_menu *) user_data;
    rot_params_vws->inc_deg = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
/*	printf("radius %d\n", rot_params_vws->inc_deg);*/
}

static void rot_movie_FPS_CB(GtkWidget *entry, gpointer user_data){
    struct rotation_params_menu *rot_params_vws = (struct rotation_params_menu *) user_data;
    rot_params_vws->i_FPS = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
/*    printf("FPS %d\n", rot_params_vws->i_FPS);*/
}

struct rotation_params_menu * init_rotation_parameter_menu(void){
    struct rotation_params_menu *rot_params_vws = alloc_rotation_parameters_menu();
    
    rot_params_vws->rot_axis_model =  gtk_string_list_new(axis_list);
    rot_params_vws->rot_axis_button = init_list_button_by_list_model(rot_params_vws->rot_axis_model);
    g_signal_connect(G_OBJECT(rot_params_vws->rot_axis_button), "notify::selected-item", 
                     G_CALLBACK (selected_rot_axis_CB), G_OBJECT(rot_params_vws));
    
    rot_params_vws->adj_rot_increment
            = gtk_adjustment_new(rot_params_vws->inc_deg, 0.0, 180.0, 1, 1, 0.0);
    rot_params_vws->spin_rot_increment = gtk_spin_button_new(rot_params_vws->adj_rot_increment, 0, 1);
    gtk_spin_button_set_digits(GTK_SPIN_BUTTON(rot_params_vws->spin_rot_increment), 0);
    g_signal_connect(G_OBJECT(rot_params_vws->spin_rot_increment), "value-changed",
                     G_CALLBACK(rotation_increment_CB),G_OBJECT(rot_params_vws));
    
    rot_params_vws->adj_rot_FPS
            =  gtk_adjustment_new(rot_params_vws->i_FPS, 1, 180, 1, 1, 0.0);
    rot_params_vws->spin_rot_FPS = gtk_spin_button_new(rot_params_vws->adj_rot_FPS, 0, 1);
    gtk_spin_button_set_digits(GTK_SPIN_BUTTON(rot_params_vws->spin_rot_FPS), 0);
    g_signal_connect(G_OBJECT(rot_params_vws->spin_rot_FPS), "value-changed",
                     G_CALLBACK(rot_movie_FPS_CB), G_OBJECT(rot_params_vws));
    return rot_params_vws;
}

void set_rotation_parameters_menu(struct rotation_params_menu *rot_params_vws){
    init_rotation_axis_dropdown(rot_params_vws->iaxis_rot, rot_params_vws->rot_axis_button);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(rot_params_vws->spin_rot_increment), 
                              rot_params_vws->inc_deg);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(rot_params_vws->spin_rot_FPS), 
                              rot_params_vws->i_FPS);
    return;
}

void dealloc_rotation_parameter_menu(struct rotation_params_menu *rot_params_vws){
    g_object_unref(rot_params_vws->rot_axis_model);
    g_object_unref(rot_params_vws->adj_rot_increment);
    g_object_unref(rot_params_vws->adj_rot_FPS);

    g_object_unref(rot_params_vws->rot_axis_button);
    g_object_unref(rot_params_vws->spin_rot_increment);
    g_object_unref(rot_params_vws->spin_rot_FPS);
    
    free(rot_params_vws);
    return;
};
