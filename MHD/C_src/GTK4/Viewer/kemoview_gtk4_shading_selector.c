/***********************************************************************
 *  kemoview_gtk4_shading_selector.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 ***********************************************************************/
#include "kemoview_gtk4_shading_selector.h"

const char * const hd_Smooth = "Smooth surface"; //  SMOOTH_SHADE
const char * const hd_Flat =   "Flat surface";   //  FLAT_SHADE

const char * const shading_mode_list[] = {hd_Smooth,
                                          hd_Flat,
                                          NULL};


static struct shading_mode_menu * alloc_shading_mode_menu(void){
    struct shading_mode_menu *shading_mode_vws;
    shading_mode_vws = (struct shading_mode_menu *) malloc(sizeof(struct shading_mode_menu));
    if (shading_mode_vws == NULL) {
        printf("malloc error for shading_mode_menu \n");
        exit(0);
    }
    return shading_mode_vws;
};

static int find_shading_mode_switch(const char *text){
    int iflag_shading = SMOOTH_SHADE;
    if(kemoview_compare_string((int) strlen(text), text, hd_Flat) > 0){iflag_shading = FLAT_SHADE;};
    
    printf("Selected shading mode %d %s\n", iflag_shading, text);
    return iflag_shading;
}

/*    Buttons to set shading mode  */
static void selected_shading_mode_CB(GtkDropDown *dropdown,
                                     GParamSpec *pspec,
                                     gpointer user_data)
{
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
/* The dropdown model returns a GtkStringObject when created from strings */
    GtkStringObject *selected_item = GTK_STRING_OBJECT(gtk_drop_down_get_selected_item(dropdown));
    
    if(selected_item == NULL) return;
    const char *text = gtk_string_object_get_string(selected_item);
    kemoview_set_object_property_flags(SHADING_SWITCH, find_shading_mode_switch(text),
                                       kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
    return;
}

struct shading_mode_menu * init_shading_mode_button(struct kemoviewer_gl_type *kemo_gl){
    struct shading_mode_menu *shading_mode_vws = alloc_shading_mode_menu();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    
    GtkStringList *shading_mode_model = gtk_string_list_new(shading_mode_list);
    shading_mode_vws->shading_mode_button = init_list_button_by_list_model(shading_mode_model);
    
    g_signal_connect(G_OBJECT(shading_mode_vws->shading_mode_button), "notify::selected-item", 
                     G_CALLBACK (selected_shading_mode_CB), G_OBJECT(entry_buf));
    
    shading_mode_vws->box_shading_mode = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(shading_mode_vws->box_shading_mode), gtk_label_new("Shading mode: "));
    gtk_box_append(GTK_BOX(shading_mode_vws->box_shading_mode), 
                   shading_mode_vws->shading_mode_button);
    return shading_mode_vws;
}

void set_shading_mode_button(struct kemoviewer_gl_type *kemo_gl,
                             struct shading_mode_menu *shading_mode_vws){
    int iflag_shading = kemoview_get_object_property_flags(kemo_gl->kemoview_data, SHADING_SWITCH);
	if(iflag_shading == FLAT_SHADE){
		gtk_drop_down_set_selected(GTK_DROP_DOWN(shading_mode_vws->shading_mode_button), 1);
	} else {
		gtk_drop_down_set_selected(GTK_DROP_DOWN(shading_mode_vws->shading_mode_button), 0);
	};
    return;
}

void dealloc_shading_mode_menu(struct shading_mode_menu *shading_mode_vws){
    g_object_unref(shading_mode_vws->shading_mode_button);
    g_object_unref(shading_mode_vws->box_shading_mode);
    free(shading_mode_vws);
    return;
};

