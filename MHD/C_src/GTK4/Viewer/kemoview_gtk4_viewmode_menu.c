/***********************************************************************
 *  kemoview_gtk4_viewmode_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_viewmode_menu.h"

const char * const hd_3Dview =  "3D-View";     //  VIEW_3D
const char * const hd_Stereo =  "Stereo-View"; //  VIEW_STEREO
const char * const hd_Mapview = "Map-View";    //  VIEW_MAP
const char * const hd_XYview =  "XY-View";     //  VIEW_XY
const char * const hd_XZview =  "XZ-View";     //  VIEW_XZ
const char * const hd_YZview =  "YZ-View";     //  VIEW_YZ

const char * const view_modes[] = {hd_3Dview,
                                   hd_Stereo,
                                   hd_Mapview,
                                   hd_XYview,
                                   hd_XZview,
                                   hd_YZview,
                                   NULL};


static struct viewmode_button_menu * alloc_viewmode_button_menu(void){
    struct viewmode_button_menu *viewmode_vws;
    viewmode_vws = (struct viewmode_button_menu *) malloc(sizeof(struct viewmode_button_menu));
    if (viewmode_vws == NULL) {
        printf("malloc error for viewmode_button_menu \n");
        exit(0);
    }
    return viewmode_vws;
};



static void init_viewmode_dropdown(int iflag_mode, GtkWidget *viewmode_button){
    if(iflag_mode == VIEW_YZ){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(viewmode_button), 5);
    }else if(iflag_mode == VIEW_XZ){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(viewmode_button), 4);
    }else if(iflag_mode == VIEW_XY){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(viewmode_button), 3);
    }else if(iflag_mode == VIEW_MAP){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(viewmode_button), 2);
    }else if(iflag_mode == VIEW_STEREO){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(viewmode_button), 1);
    } else {
        gtk_drop_down_set_selected(GTK_DROP_DOWN(viewmode_button), 0);
    };
    return;
}

static int find_selected_viewmode_id(const char *text){
    int index_mode = -100;
    if(kemoview_compare_string((int) strlen(text), text, hd_Stereo) > 0){index_mode = VIEW_STEREO;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_Mapview) > 0){index_mode = VIEW_MAP;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_XYview) > 0){index_mode = VIEW_XY;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_XZview) > 0){index_mode = VIEW_XZ;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_YZview) > 0){index_mode = VIEW_YZ;}
    else {index_mode = VIEW_3D;};
    return index_mode;
}

static void selected_viewmode_CB(GtkDropDown *dropdown,
                                         GParamSpec *pspec,
                                         gpointer user_data){
    struct stereo_view_widgets *stereo_menu
            = (struct stereo_view_widgets *) g_object_get_data(G_OBJECT(user_data), "stereo_views");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
/* The dropdown model returns a GtkStringObject when created from strings */
    GtkStringObject *selected_item = GTK_STRING_OBJECT(gtk_drop_down_get_selected_item(dropdown));
    
    if(selected_item == NULL) return;
    const char *text = gtk_string_object_get_string (selected_item);
    int index_mode = find_selected_viewmode_id(text);
    printf("stereo_menu %p\n", stereo_menu);
    printf("index_mode %d\n", index_mode);
    set_GLFW_viewtype(index_mode, kemo_gl, stereo_menu);
}

struct viewmode_button_menu *  init_viewmode_button_menu(struct kemoviewer_gl_type *kemo_gl,
                                                         struct view_widgets *view_menu){
    struct viewmode_button_menu *viewmode_vws = alloc_viewmode_button_menu();
    
    printf("stereo_menu %p\n", view_menu->stereo_menu);
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl",  (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "stereo_views",  (gpointer) view_menu->stereo_menu);
    
    /* A dropdown using an expression to obtain strings */
    GtkStringList *viewmode_model = gtk_string_list_new(view_modes);
    viewmode_vws->viewmode_button = init_list_button_by_list_model(viewmode_model);
    
    g_signal_connect(viewmode_vws->viewmode_button, "notify::selected-item",
                     G_CALLBACK (selected_viewmode_CB), G_OBJECT(entry_buf));
    
    viewmode_vws->box_viewmode = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(viewmode_vws->box_viewmode), gtk_label_new("View type: "));
    gtk_box_append(GTK_BOX(viewmode_vws->box_viewmode), viewmode_vws->viewmode_button);
    
    return viewmode_vws;
}

void set_current_viewmode_menu(struct kemoviewer_gl_type *kemo_gl,
                               struct viewmode_button_menu *viewmode_vws){
    int iflag_mode = kemoview_get_view_type_flag(kemo_gl->kemoview_data);
    init_viewmode_dropdown(iflag_mode, viewmode_vws->viewmode_button);
    return;
}

void dealloc_viewmode_button_menu(struct viewmode_button_menu *viewmode_vws){
    g_object_unref(viewmode_vws->box_viewmode);
    g_object_unref(viewmode_vws->viewmode_button);
    free(viewmode_vws);
    return;
}
