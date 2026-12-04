/***********************************************************************
 *  kemoview_gtk4_rotation_expander.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_rotation_expander.h"

struct rotation_gtk_menu * alloc_rotation_gtk_menu(void){
    struct rotation_gtk_menu *rot_gmenu
            = (struct rotation_gtk_menu *)  malloc(sizeof(struct rotation_gtk_menu));
    if(rot_gmenu == NULL) {
        printf("malloc error for rotation_gtk_menu \n");
        exit(0);
    }
 return rot_gmenu;
};

/*    Buttons to invoke rotation view or to save rotation movie    */
static void kemoview_save_rot_images_CB(GObject *source,
                                        GAsyncResult *result,
                                        gpointer data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(data), "kemoview_gl");
    struct rotation_params_menu *rot_params_vws 
            = (struct rotation_params_menu *) g_object_get_data(G_OBJECT(data), "rotation_params");
    
    GFile *file = gfile_from_kemoview_save_dialog(GTK_FILE_DIALOG(source), result);
    if(!file) return;
    struct kv_string *filename = kemoview_init_kvstring_by_string(g_file_get_path(file));
    struct kv_string *stripped_ext = kemoview_alloc_kvstring();
    struct kv_string *file_prefix = kemoview_alloc_kvstring();
    kemoview_get_ext_from_file_name(filename, file_prefix, stripped_ext);
    
    int id_movie_fmt = kemoview_set_movie_file_format_id(stripped_ext);
    printf("id_format %d %d \n", rot_params_vws->id_fmt_rot, id_movie_fmt);
    if(id_movie_fmt < 0) {id_movie_fmt = rot_params_vws->id_fmt_rot;};
	kemoview_free_kvstring(stripped_ext);
	kemoview_free_kvstring(filename);
    g_object_unref(file);
    if(id_movie_fmt == 0) return;
    
    sel_write_rotate_views(kemo_gl, id_movie_fmt, file_prefix,
                           rot_params_vws->i_FPS, rot_params_vws->iaxis_rot,
                           rot_params_vws->inc_deg);
    kemoview_free_kvstring(file_prefix);
    return;
};

static void rotation_save_CB(GtkButton *button, gpointer user_data){
    GtkWidget *window = GTK_WIDGET(g_object_get_data(G_OBJECT(user_data), "parent"));
    struct rotation_params_menu *rot_params_vws 
            = (struct rotation_params_menu *) g_object_get_data(G_OBJECT(user_data), "rotation_params");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    GtkFileDialog *dialog = gtk_file_dialog_new();
    GtkFileFilter *filter = gtk_file_filter_new();
    GCancellable *cancellable = g_cancellable_new();
    g_cancellable_cancel(cancellable);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer)   kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "rotation_params", (gpointer) rot_params_vws);
    gtk_file_dialog_save(dialog, GTK_WINDOW(window), cancellable, 
                         kemoview_save_rot_images_CB, G_OBJECT(entry_buf));
    g_object_unref(filter);
    g_object_unref(cancellable);
    return;
};

static void rotation_view_CB(GtkButton *button, gpointer user_data){
    GtkWidget *window = GTK_WIDGET(g_object_get_data(G_OBJECT(user_data), "parent"));
    struct rotation_params_menu *rot_params_vws 
            = (struct rotation_params_menu *) g_object_get_data(G_OBJECT(user_data), "rotation_params");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    gtk_window_set_focus(GTK_WINDOW(window), NULL);
    draw_rotate_views(kemo_gl, rot_params_vws->iaxis_rot, rot_params_vws->inc_deg, IONE);
    return;
};

/*   Construct rotation menu expander    */
struct rotation_gtk_menu * init_rotation_menu_expander(struct kemoviewer_gl_type *kemo_gl,
                                                       GtkWidget *window){
    struct rotation_gtk_menu *rot_gmenu = alloc_rotation_gtk_menu();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "parent",          (gpointer) window);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl",     (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "rotation_params", (gpointer) rot_gmenu->rot_params_vws);
    
    rot_gmenu->rotView_Button = gtk_button_new_with_label("View Rotation");
    g_signal_connect(G_OBJECT(rot_gmenu->rotView_Button), "clicked", 
                     G_CALLBACK(rotation_view_CB), G_OBJECT(entry_buf));
    rot_gmenu->rotSave_Button = gtk_button_new_with_label("Save Rotation");
    g_signal_connect(G_OBJECT(rot_gmenu->rotSave_Button), "clicked", 
                     G_CALLBACK(rotation_save_CB), G_OBJECT(entry_buf));
    
    rot_gmenu->rot_params_vws = init_rotation_parameter_menu();
    
    rot_gmenu->grid_rotation_menu = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu),
                    gtk_label_new("Rotation axis: "),              0, 0, 2, 1);
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu),
                    rot_gmenu->rot_params_vws->rot_axis_button,    2, 0, 2, 1);
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu), 
                    gtk_label_new("Step (Deg.): "),                0, 1, 2, 1);
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu), 
                    rot_gmenu->rot_params_vws->spin_rot_increment, 2, 1, 2, 1);
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu), 
                    gtk_label_new("Step (Deg.): "),                0, 2, 2, 1);
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu), 
                    rot_gmenu->rot_params_vws->spin_rot_FPS,       2, 2, 2, 1);
    
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu), 
                    rot_gmenu->rotView_Button,                     0, 3, 2, 1);
    gtk_grid_attach(GTK_GRID(rot_gmenu->grid_rotation_menu), 
                    rot_gmenu->rotSave_Button,                     2, 3, 2, 1);
    
    rot_gmenu->frame_rotation = wrap_into_scroll_expansion_gtk4("Rotation", 360, 160, window,
                                                                rot_gmenu->grid_rotation_menu);
    return rot_gmenu;
}

void set_rotation_menu(struct rotation_gtk_menu *rot_gmenu){
    set_rotation_parameters_menu(rot_gmenu->rot_params_vws);
};

void dealloc_rotation_menu(struct rotation_gtk_menu *rot_gmenu){
    dealloc_rotation_parameter_menu(rot_gmenu->rot_params_vws);
    g_object_unref(rot_gmenu->rotView_Button);
    g_object_unref(rot_gmenu->rotSave_Button);
    
    g_object_unref(rot_gmenu->grid_rotation_menu);
    g_object_unref(rot_gmenu->frame_rotation);
    free(rot_gmenu);
    return;
};
