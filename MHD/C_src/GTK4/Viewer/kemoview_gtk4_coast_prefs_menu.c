/***********************************************************************
 *  kemoview_gtk4_coast_prefs_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_coast_prefs_menu.h"

const char * const hd_Tube =  "Tube";  //  IFLAG_ON
const char * const hd_Line =  "Line";  //  IFLAG_OFF

const char * const line_fmt_list[] = {hd_Tube,
                                       hd_Line,
                                       NULL};

static struct coastline_pref_menu * alloc_coastline_pref_menu(void){
    struct coastline_pref_menu *coastline_vws;
    coastline_vws = (struct coastline_pref_menu *) malloc(sizeof(struct coastline_pref_menu));
    if (coastline_vws == NULL) {
        printf("malloc error for coastline_pref_menu \n");
        exit(0);
    }
    return coastline_vws;
};

/*    Buttons to set line format  */
static void init_tube_switch_dropdown(int iflag_tube,
                                      GtkWidget *coastline_pref_button){
	if(iflag_tube == IFLAG_ON){
		gtk_drop_down_set_selected(GTK_DROP_DOWN(coastline_pref_button), 0);
	} else {
		gtk_drop_down_set_selected(GTK_DROP_DOWN(coastline_pref_button), 1);
	};
    return;
}

static int find_selected_tube_switch(const char *text){
    int iflag_tube = IFLAG_OFF;
    if(kemoview_compare_string((int) strlen(text), text, hd_Tube) > 0){iflag_tube = IFLAG_ON;};
    
    printf("Selected tube switch %d %s\n", iflag_tube, text);
    return iflag_tube;
}

static void selected_line_format_CB(GtkDropDown *dropdown,
                                    GParamSpec *pspec,
                                    gpointer user_data)
{
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
/* The dropdown model returns a GtkStringObject when created from strings */
    GtkStringObject *selected_item = GTK_STRING_OBJECT(gtk_drop_down_get_selected_item(dropdown));
    
    if(selected_item == NULL) return;
    const char *text = gtk_string_object_get_string(selected_item);
    kemoview_set_view_integer(COASTLINE_TUBE, find_selected_tube_switch(text),
                              kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
    return;
}

struct coastline_pref_menu * init_coastline_pref_menu(struct kemoviewer_gl_type *kemo_gl){
    struct coastline_pref_menu *coastline_vws = alloc_coastline_pref_menu();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    
    GtkStringList *line_format_model = gtk_string_list_new(line_fmt_list);
    coastline_vws->coastline_pref_button = init_list_button_by_list_model(line_format_model);
    g_signal_connect(G_OBJECT(coastline_vws->coastline_pref_button), "notify::selected-item", 
                     G_CALLBACK (selected_line_format_CB), G_OBJECT(entry_buf));
    
    GtkWidget *hbox_coasttube = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(hbox_coasttube), gtk_label_new("Coastline type: "));
    gtk_box_append(GTK_BOX(hbox_coasttube), coastline_vws->coastline_pref_button);
    
    coastline_vws->frame_coastline_pref = wrap_into_frame_gtk4("Coastline type", hbox_coasttube);
    return coastline_vws;
}

void set_coastline_pref_menu(struct kemoviewer_gl_type *kemo_gl,
                             struct coastline_pref_menu *coastline_vws){
    int iflag_tube = kemoview_get_view_integer(kemo_gl->kemoview_data, COASTLINE_TUBE);
    init_tube_switch_dropdown(iflag_tube, coastline_vws->coastline_pref_button);
    return;
};

void dealloc_coastline_pref_menu(struct coastline_pref_menu *coastline_vws){
    g_object_unref(coastline_vws->coastline_pref_button);
    g_object_unref(coastline_vws->frame_coastline_pref);
    free(coastline_vws);
    return;
};
