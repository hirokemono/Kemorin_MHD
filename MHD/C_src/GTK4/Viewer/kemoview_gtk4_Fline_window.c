/***********************************************************************
 *  kemoview_gtk4_Fline_window.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_Fline_window.h"


static void close_fline_CB(GtkButton *button, gpointer user_data){
    struct fline_gtk_window_view *fline_win_vws
            = (struct fline_gtk_window_view *) g_object_get_data(G_OBJECT(button), "flineWinView");
    struct evolution_gtk_menu *evo_gmenu 
            = (struct evolution_gtk_menu *) g_object_get_data(G_OBJECT(button), "evoMenu");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(button), "kemoview_gl");

	kemoview_close_fieldline_view(kemo_gl->kemoview_data);
	
    gtk_window_destroy(GTK_WINDOW(fline_win_vws->flineWin));
    activate_evolution_menu(kemo_gl, evo_gmenu);
    draw_full_gl(kemo_gl);
};


static void fline_field_select_CB(GtkDropDown *dropdown,
                                  GParamSpec *pspec,
                                  gpointer user_data){
    struct fline_gtk_window_view *fline_win_vws
            = (struct fline_gtk_window_view *) g_object_get_data(G_OBJECT(user_data), "flineWinView");
//    struct evolution_gtk_menu *evo_gmenu 
//            = (struct evolution_gtk_menu *) g_object_get_data(G_OBJECT(user_data), "evoMenu");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    if(kemoview_field_select_CB(kemo_gl, fline_win_vws->fline_gmenu->id_fline_mode, dropdown) < 0) return;
//    replace_fline_frame(kemo_gl, fline_win_vws, evo_gmenu);
    set_fieldline_menu_parameters(kemo_gl, fline_win_vws->fline_gmenu);
    
    draw_full_gl(kemo_gl);
    return;
};

static GtkWidget * init_fline_draw_field_hbox(struct kemoviewer_gl_type *kemo_gl,
                                              struct fline_gtk_window_view *fline_win_vws,
                                              struct evolution_gtk_menu *evo_gmenu){
    GtkWidget *hbox_field;
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl",  (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "flineWinView", (gpointer) fline_win_vws);
    g_object_set_data(G_OBJECT(entry_buf), "evoMenu",      (gpointer) evo_gmenu);
    
    const char * const null_text_list[] = {NULL};
    fline_win_vws->fline_field_model = gtk_string_list_new(null_text_list);
    reset_psf_field_model(kemo_gl, fline_win_vws->fline_gmenu->id_fline_mode,
                          fline_win_vws->fline_field_model);
    fline_win_vws->combobox_field = init_list_button_by_list_model(fline_win_vws->fline_field_model);
    g_signal_connect(G_OBJECT(fline_win_vws->combobox_field), "notify::selected-item",
                     G_CALLBACK(fline_field_select_CB), G_OBJECT(entry_buf));
    
    int id_menu = set_selected_psf_field_list(kemo_gl, fline_win_vws->fline_gmenu->id_fline_mode,
                                              fline_win_vws->fline_field_model);
    gtk_drop_down_set_selected(GTK_DROP_DOWN(fline_win_vws->combobox_field), id_menu);
    
    hbox_field = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(hbox_field), gtk_label_new("Field: "));
    gtk_box_append(GTK_BOX(hbox_field), fline_win_vws->combobox_field);
    return hbox_field;
}


static void fline_component_select_CB(GtkDropDown *dropdown,
                                      GParamSpec *pspec,
                                      gpointer user_data){
    struct fline_gtk_window_view *fline_win_vws
            = (struct fline_gtk_window_view *) g_object_get_data(G_OBJECT(user_data), "flineWinView");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    if(kemoview_component_select(kemo_gl, fline_win_vws->fline_gmenu->id_fline_mode, dropdown) < 0) return;
    set_fieldline_menu_parameters(kemo_gl, fline_win_vws->fline_gmenu);
    
    draw_full_gl(kemo_gl);
    return;
};


static GtkWidget * init_fline_color_component_hbox(struct kemoviewer_gl_type *kemo_gl,
                                                   struct fline_gtk_window_view *fline_win_vws){
    GtkWidget *hbox_component;
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer)  kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "flineWinView", (gpointer)  fline_win_vws);
    
    const char * const null_text_list[] = {NULL};
    fline_win_vws->fline_component_model = gtk_string_list_new(null_text_list);
    reset_psf_component_model(kemo_gl, fline_win_vws->fline_gmenu->id_fline_mode,
                              fline_win_vws->fline_component_model);
    fline_win_vws->combobox_comp = init_list_button_by_list_model(fline_win_vws->fline_component_model);
    g_signal_connect(G_OBJECT(fline_win_vws->combobox_comp), "notify::selected-item",
                     G_CALLBACK(fline_component_select_CB), G_OBJECT(entry_buf));
    
    int id_menu = set_selected_psf_component_list(kemo_gl, fline_win_vws->fline_gmenu->id_fline_mode,
                                                  fline_win_vws->fline_component_model);
    gtk_drop_down_set_selected(GTK_DROP_DOWN(fline_win_vws->combobox_comp), id_menu);
    
    hbox_component = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(hbox_component), gtk_label_new("Component: "));
    gtk_box_append(GTK_BOX(hbox_component), fline_win_vws->combobox_comp);
    return hbox_component;
}


static GtkWidget * set_fieldline_menu_box(struct kemoviewer_gl_type *kemo_gl,
                                          struct fline_gtk_window_view *fline_win_vws,
                                          struct evolution_gtk_menu *evo_gmenu){
    fline_win_vws->closeButton = gtk_button_new_with_label("Close Fieldline");
    
    g_object_set_data(G_OBJECT(fline_win_vws->closeButton), "kemoview_gl",  (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(fline_win_vws->closeButton), "flineWinView", (gpointer) fline_win_vws);
    g_object_set_data(G_OBJECT(fline_win_vws->closeButton), "evoMenu",      (gpointer) evo_gmenu);
    
    g_signal_connect(G_OBJECT(fline_win_vws->closeButton), "clicked",
                     G_CALLBACK(close_fline_CB), NULL);
    
    fline_win_vws->fline_gmenu = init_fieldline_menu_hbox(kemo_gl, fline_win_vws->flineWin);
    GtkWidget *hbox_field =     init_fline_draw_field_hbox(kemo_gl, fline_win_vws, evo_gmenu);
    GtkWidget *hbox_component = init_fline_color_component_hbox(kemo_gl, fline_win_vws);
    
    GtkWidget *fline_hbox = gtk_box_new(GTK_ORIENTATION_VERTICAL, 10);
    gtk_box_append(GTK_BOX(fline_hbox), fline_win_vws->closeButton);
    gtk_box_append(GTK_BOX(fline_hbox), hbox_field);
    gtk_box_append(GTK_BOX(fline_hbox), hbox_component);
    gtk_box_append(GTK_BOX(fline_hbox), fline_win_vws->fline_gmenu->fline_color_frame);
    
	return fline_hbox;
}

static GtkWidget * init_fline_frame(struct kemoviewer_gl_type *kemo_gl,
                                    struct fline_gtk_window_view *fline_win_vws,
                                    struct evolution_gtk_menu *evo_gmenu){
    GtkWidget * flineFrame;
    GtkWidget *fline_hbox = set_fieldline_menu_box(kemo_gl, fline_win_vws, evo_gmenu);
    flineFrame = wrap_into_frame_gtk4("Fieldline", fline_hbox);
    return flineFrame;
}

/*
void replace_fline_frame(struct kemoviewer_gl_type *kemo_gl,
                         struct fline_gtk_window_view *fline_win_vws,
                         struct evolution_gtk_menu *evo_gmenu){
    gtk_window_destroy(GTK_WINDOW(fline_win_vws->fline_frame));
    fline_win_vws->fline_frame = init_fline_frame(kemo_gl, fline_win_vws, evo_gmenu);
                                                
    gtk_window_set_child(GTK_WINDOW(fline_win_vws->flineWin), fline_win_vws->fline_frame);
    gtk_widget_set_visible(fline_win_vws->flineWin, TRUE);
    gtk_widget_queue_draw(fline_win_vws->flineWin);
    return;
}
*/

void init_fline_window(struct kemoviewer_gl_type *kemo_gl,
                       struct fline_gtk_window_view *fline_win_vws,
                       struct evolution_gtk_menu *evo_gmenu,
                       GtkWidget *main_window){
    if(fline_win_vws->iflag_flineBox > 0){gtk_window_destroy(GTK_WINDOW(fline_win_vws->flineWin));};
    fline_win_vws->iflag_flineBox = kemoview_get_VIZ_draw_flags(kemo_gl->kemoview_data,
                                                                FIELDLINE_RENDERING);
    printf("fieldline window %d \n", fline_win_vws->iflag_flineBox);
    if(fline_win_vws->iflag_flineBox == 0){return;};

    fline_win_vws->flineWin = gtk_window_new();
    gtk_window_set_title(GTK_WINDOW(fline_win_vws->flineWin), "Fieldline");
    gtk_widget_set_size_request(fline_win_vws->flineWin, 150, -1);
    g_signal_connect(fline_win_vws->flineWin, "close-request",
                     G_CALLBACK(close_fline_CB), NULL);
    
    fline_win_vws->fline_frame = init_fline_frame(kemo_gl, fline_win_vws, evo_gmenu);
    gtk_widget_set_margin_top(fline_win_vws->fline_frame,    5);
    gtk_widget_set_margin_bottom(fline_win_vws->fline_frame, 5);
    gtk_widget_set_margin_start(fline_win_vws->fline_frame,  5);
    gtk_widget_set_margin_end(fline_win_vws->fline_frame,    5);
    
    gtk_window_set_child(GTK_WINDOW(fline_win_vws->flineWin), fline_win_vws->fline_frame);
    gtk_widget_set_visible(fline_win_vws->flineWin, TRUE);
    return;
}

struct fline_gtk_window_view * alloc_fline_gtk_window_view(void){
    struct fline_gtk_window_view *fline_win_vws;
    fline_win_vws = (struct fline_gtk_window_view *) malloc(sizeof(struct fline_gtk_window_view));
    if (fline_win_vws == NULL) {
        printf("malloc error for fline_gtk_window_view \n");
        exit(0);
    }
    fline_win_vws->iflag_flineBox = 0;
    return fline_win_vws;
};

void dealloc_fline_gtk_window(struct fline_gtk_window_view *fline_win_vws){
    dealloc_fieldline_gtk_menu(fline_win_vws->fline_gmenu);
    g_object_unref(fline_win_vws->closeButton);
    g_object_unref(fline_win_vws->fline_frame);
    g_object_unref(fline_win_vws->flineWin);
    free(fline_win_vws);
    return;
};
