/***********************************************************************
 *  kemoview_gtk4_preference_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_preference_menu.h"

struct preference_view * alloc_preference_view(void){
    struct preference_view *pref_vws
            = (struct preference_view *) malloc(sizeof(struct preference_view));
    if (pref_vws == NULL) {
        printf("malloc error for preference_view\n");
        exit(0);
    }
    return pref_vws;
};


/*   BAckground color cell   */
struct background_color_menu * alloc_background_color_menu(void){
    struct background_color_menu *bg_color_vws
            = (struct background_color_menu *) malloc(sizeof(struct background_color_menu));
    if (bg_color_vws == NULL) {
        printf("malloc error for background_color_menu\n");
        exit(0);
    }
    return bg_color_vws;
};

static void set_background_CB(GObject    *object,
                              GParamSpec *pspec,
                              gpointer    user_data){
    GtkColorDialogButton *color_button = GTK_COLOR_DIALOG_BUTTON(object);
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(object, "kemoview_gl");
    
    const GdkRGBA *rgba = gtk_color_dialog_button_get_rgba(color_button);
    float color[4];
    set_RGB_from_GTK(rgba, color);
    kemoview_set_background_color(color, kemo_gl->kemoview_data);
//    printf("updated %f %f %f %f\n", color[0], color[1], color[2], color[3]);
    
    kemoview_gl_background_color(kemo_gl->kemoview_data);
    draw_fast_gl(kemo_gl);
    kemoview_gl_background_color(kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
    
    return;
};

static struct background_color_menu * init_background_frame(struct kemoviewer_gl_type *kemo_gl){
    struct background_color_menu *bg_color_vws = alloc_background_color_menu();
    
    bg_color_vws->bg_color_dialog = gtk_color_dialog_new();
    gtk_color_dialog_set_title(bg_color_vws->bg_color_dialog, "Choose a color");
    gtk_color_dialog_set_with_alpha (bg_color_vws->bg_color_dialog, TRUE); // Allow transparency
    
    bg_color_vws->bg_color_button = gtk_color_dialog_button_new(bg_color_vws->bg_color_dialog);
    
    g_object_set_data(G_OBJECT(bg_color_vws->bg_color_button), "kemoview_gl", (gpointer) kemo_gl);
    g_signal_connect(bg_color_vws->bg_color_button, "notify::rgba",
                     G_CALLBACK(set_background_CB), NULL);
    
    
    GtkWidget *hbox_bg_hbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(hbox_bg_hbox), gtk_label_new("Background color: "));
    gtk_box_append(GTK_BOX(hbox_bg_hbox), bg_color_vws->bg_color_button);
    
    bg_color_vws->frame_background = wrap_into_frame_gtk4("Background", hbox_bg_hbox);
    return bg_color_vws;
}

static void set_background_color_menu(struct kemoviewer_gl_type *kemo_gl,
                                      struct background_color_menu *bg_color_vws){
    GdkRGBA bg_rgba;
    float color[4];
    kemoview_get_background_color(kemo_gl->kemoview_data, color);
    set_RGB_to_GTK(color, &bg_rgba);
    gtk_color_dialog_button_set_rgba(GTK_COLOR_DIALOG_BUTTON(bg_color_vws->bg_color_button), 
                                     &bg_rgba);
    return;
};

static void dealloc_background_color_menu(struct background_color_menu *bg_color_vws){
    g_object_unref(bg_color_vws->bg_color_dialog);
    g_object_unref(bg_color_vws->bg_color_button);
    g_object_unref(bg_color_vws->frame_background);
    free(bg_color_vws);
    return;
};


struct preference_view * init_preference_scrollbox(struct kemoviewer_gl_type *kemo_gl,
                                                   GtkWidget *pref_window, GtkWidget *window){
    struct preference_view *pref_vws = alloc_preference_view();
    
    pref_vws->bg_color_vws =      init_background_frame(kemo_gl);
    pref_vws->lighting_vws =      init_lighting_menu(kemo_gl, pref_window);
    pref_vws->shading_vws =       init_shading_mode_frame(kemo_gl);
    pref_vws->tube_menu_vws =     init_tube_pref_menu(kemo_gl);
    pref_vws->coastline_vws =     init_coastline_pref_menu(kemo_gl);
    pref_vws->axis_position_vws = init_axis_position_menu(kemo_gl);
    pref_vws->FPS_test_vws =      init_FPS_test_menu_frame(kemo_gl, window);
    pref_vws->num_threads_vws =   init_num_threads_menu(kemo_gl);
    pref_vws->image_format_vws =  init_image_format_frame(kemo_gl);
    
    GtkWidget *pref_vbox = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->bg_color_vws->frame_background);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->num_threads_vws->frame_NumThread);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->image_format_vws->frame_image_format);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->lighting_vws->frame_lighting_menu);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->tube_menu_vws->frame_tube_pref);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->shading_vws->frame_shading_vws);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->coastline_vws->frame_coastline_pref);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->axis_position_vws->frame_spin_axis);
    gtk_box_append(GTK_BOX(pref_vbox), pref_vws->FPS_test_vws->frame_FPStest);
    
    pref_vws->scroll_pref = wrap_into_scrollbox_gtk4(400, 400, pref_vbox);
    return pref_vws;
}

void set_preference_vbox(struct kemoviewer_gl_type *kemo_gl,
                         struct preference_view *pref_vws){
    set_image_format_menu(kemo_gl, pref_vws->image_format_vws);
    set_background_color_menu(kemo_gl, pref_vws->bg_color_vws);
    set_lighting_menu(kemo_gl, pref_vws->lighting_vws);
    set_num_threads_menu(kemo_gl, pref_vws->num_threads_vws);
    set_FPS_test_menu(kemo_gl, pref_vws->FPS_test_vws);
    set_axis_position_menu(kemo_gl, pref_vws->axis_position_vws);
    set_shading_mode_view_frame(kemo_gl, pref_vws->shading_vws);
    set_tube_pref_menu(kemo_gl, pref_vws->tube_menu_vws);
    set_coastline_pref_menu(kemo_gl, pref_vws->coastline_vws);
    return;
};


void dealloc_preference_view(struct preference_view *pref_vws){
    dealloc_image_format_menu(pref_vws->image_format_vws);
    dealloc_background_color_menu(pref_vws->bg_color_vws);
    dealloc_num_threads_menu(pref_vws->num_threads_vws);
    dealloc_FPS_test_menu(pref_vws->FPS_test_vws);
    dealloc_shading_mode_views(pref_vws->shading_vws);
    dealloc_axis_position_menu(pref_vws->axis_position_vws);
    dealloc_tube_pref_menu(pref_vws->tube_menu_vws);
    dealloc_coastline_pref_menu(pref_vws->coastline_vws);
    dealloc_lighting_menu(pref_vws->lighting_vws);
    
    g_object_unref(pref_vws->scroll_pref);
    free(pref_vws);
    return;
};
