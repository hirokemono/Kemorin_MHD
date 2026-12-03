/***********************************************************************
 *  kemoview_gtk4_evolution_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_evolution_menu.h"

struct evolution_gtk_menu * alloc_evoluaiton_menu(void){
    struct evolution_gtk_menu *evo_gmenu;
    evo_gmenu = (struct evolution_gtk_menu *) malloc(sizeof(struct evolution_gtk_menu));
    if(evo_gmenu == NULL) {
        printf("malloc error for evolution_gtk_menu\n");
        exit(0);
    }
	return evo_gmenu;
};

/*    Buttons to invoke rotation view or to save evolution movie    */
static struct evolution_save_menu * alloc_evolution_save_menu(void){
    struct evolution_save_menu *evo_save_vws;
    evo_save_vws = (struct evolution_save_menu *) malloc(sizeof(struct evolution_save_menu));
    if(evo_save_vws == NULL) {
        printf("malloc error for evolution_save_menu\n");
        exit(0);
    }
	return evo_save_vws;
};


static void kemoview_save_evo_images_CB(GObject *source,
                                        GAsyncResult *result,
                                        gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    struct evolution_step_menu *evo_step_vws 
            = (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evo_step");
    
    GFile *file = gfile_from_kemoview_save_dialog(GTK_FILE_DIALOG(source), result);
    if(!file) return;
    struct kv_string *filename = kemoview_init_kvstring_by_string(g_file_get_path(file));
    struct kv_string *stripped_ext = kemoview_alloc_kvstring();
    struct kv_string *file_prefix = kemoview_alloc_kvstring();
    kemoview_get_ext_from_file_name(filename, file_prefix, stripped_ext);
    
    int id_movie_fmt = kemoview_set_movie_file_format_id(stripped_ext);
    if(id_movie_fmt < 0){
        id_movie_fmt = kemoview_get_view_integer(kemo_gl->kemoview_data, MOVIE_FORMAT_FLAG);
    };
	kemoview_free_kvstring(stripped_ext);
	kemoview_free_kvstring(filename);
    g_object_unref(file);
    if(id_movie_fmt == 0) return;
    
	printf("header: %s\n", file_prefix->string);
	printf("steps: %d %d %d\n", evo_step_vws->istart_evo, evo_step_vws->iend_evo, evo_step_vws->inc_evo);
    sel_write_evolution_views(kemo_gl, id_movie_fmt, file_prefix, evo_step_vws->i_FPS,
                              evo_step_vws->istart_evo, evo_step_vws->iend_evo,
                              evo_step_vws->inc_evo);
    kemoview_free_kvstring(file_prefix);
    return;
};


static void evolution_save_CB(GtkButton *button, gpointer user_data){
    GtkWidget *window = GTK_WIDGET(g_object_get_data(G_OBJECT(user_data), "parent"));
    struct evolution_step_menu *evo_step_vws 
            = (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evo_step");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    GtkFileDialog *dialog = gtk_file_dialog_new();
    GtkFileFilter *filter = gtk_file_filter_new();
    GCancellable *cancellable = g_cancellable_new();
    g_cancellable_cancel(cancellable);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer)   kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "evo_step", (gpointer) evo_step_vws);
    gtk_file_dialog_save(dialog, GTK_WINDOW(window), cancellable, 
                         kemoview_save_evo_images_CB, G_OBJECT(entry_buf));
    g_object_unref(filter);
    g_object_unref(cancellable);
    return;
};

static void evolution_view_CB(GtkButton *button, gpointer user_data){
	struct evolution_step_menu *evo_step_vws
			= (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evo_step");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");

    draw_evolution_views(kemo_gl,
                         evo_step_vws->istart_evo,
                         evo_step_vws->iend_evo,
                         evo_step_vws->inc_evo);
    return;
};

struct evolution_save_menu * init_evolution_save_buttons(struct kemoviewer_gl_type *kemo_gl,
                                                        struct evolution_step_menu *evo_step_vws,
                                                        GtkWidget *window){
    struct evolution_save_menu *evo_save_vws = alloc_evolution_save_menu();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "parent",      (gpointer) window);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "evo_step",   (gpointer) evo_step_vws);
    
    evo_save_vws->evoView_Button = gtk_button_new_with_label("View Evolution");
    g_signal_connect(G_OBJECT(evo_save_vws->evoView_Button), "clicked", 
                     G_CALLBACK(evolution_view_CB), G_OBJECT(entry_buf));
    evo_save_vws->evoSave_Button = gtk_button_new_with_label("Save Evolution");
    g_signal_connect(G_OBJECT(evo_save_vws->evoSave_Button), "clicked", 
                     G_CALLBACK(evolution_save_CB), G_OBJECT(entry_buf));
    
    evo_save_vws->box_evo_save = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(evo_save_vws->box_evo_save), evo_save_vws->evoView_Button);
    gtk_box_append(GTK_BOX(evo_save_vws->box_evo_save), evo_save_vws->evoSave_Button);
    return evo_save_vws;
}

static void dealloc_evolution_save_menu(struct evolution_save_menu *evo_save_vws){
    g_object_unref(evo_save_vws->evoView_Button);
    g_object_unref(evo_save_vws->evoSave_Button);
    g_object_unref(evo_save_vws->box_evo_save);
    free(evo_save_vws);
    return;
};




struct evolution_gtk_menu * init_evolution_menu_expander(struct kemoviewer_gl_type *kemo_gl,
                                                         GtkWidget *window){
    struct evolution_gtk_menu *evo_gmenu = alloc_evoluaiton_menu();
    
    evo_gmenu->evo_step_vws =   init_evoluiton_menu_vbox(kemo_gl);
    evo_gmenu->evo_switch_vws = init_evoluiton_switch_grid(kemo_gl);
    evo_gmenu->evo_save_vws =   init_evolution_save_buttons(kemo_gl,
                                                            evo_gmenu->evo_step_vws,
                                                            window);
    
    GtkWidget * evo_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 5);
    gtk_box_append(GTK_BOX(evo_box), evo_gmenu->evo_switch_vws->grid_evo_switch);
    gtk_box_append(GTK_BOX(evo_box), evo_gmenu->evo_step_vws->grid_evo_step);
    gtk_box_append(GTK_BOX(evo_box), evo_gmenu->evo_save_vws->box_evo_save);
    
    evo_gmenu->scroll_evo_menu = wrap_into_scroll_expansion_gtk4("Evolution", 360, 280,
                                                                 window, evo_box);
    return evo_gmenu;
}

void activate_evolution_menu(struct kemoviewer_gl_type *kemo_gl,
                             struct evolution_gtk_menu *evo_gmenu){
    int iflag_draw_f = kemoview_get_VIZ_draw_flags(kemo_gl->kemoview_data, FIELDLINE_RENDERING);
    int iflag_draw_t = kemoview_get_VIZ_draw_flags(kemo_gl->kemoview_data, TRACER_RENDERING);
    
    int nload_psf = kemoview_get_PSF_loaded_params(kemo_gl->kemoview_data, NUM_LOADED);
    if(nload_psf > 0 || iflag_draw_f > 0 || iflag_draw_t > 0){
        gtk_widget_set_sensitive(evo_gmenu->scroll_evo_menu, TRUE);
    }else{
        gtk_widget_set_sensitive(evo_gmenu->scroll_evo_menu, FALSE);
    }
    return;
}

void set_evolution_gtk_menu(struct kemoviewer_gl_type *kemo_gl,
                            struct evolution_gtk_menu *evo_gmenu){
    set_evolution_step_menu(evo_gmenu->evo_step_vws);
    set_evolution_switchs(kemo_gl, evo_gmenu->evo_switch_vws);
    return;
};

void dealloc_evolution_gtk_menu(struct evolution_gtk_menu *evo_gmenu){
    dealloc_evolution_save_menu(evo_gmenu->evo_save_vws);
    dealloc_evolution_step_menu(evo_gmenu->evo_step_vws);
    dealloc_evolution_switchs(evo_gmenu->evo_switch_vws);
    
    g_object_unref(evo_gmenu->scroll_evo_menu);
    free(evo_gmenu);
    return;
};
