/***********************************************************************
 *  kemoview_gtk4_fileselector.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_fileselector.h"

struct submenu_windows * alloc_submenu_windows(void){
    struct submenu_windows *submenu_vws;
    submenu_vws = (struct submenu_windows *) malloc(sizeof(struct submenu_windows));
    if(submenu_vws == NULL) {
        printf("malloc error for submenu_windows\n");
        exit(0);
    }
        
    submenu_vws->psf_win_vws =    alloc_psf_gtk_window_view();
    submenu_vws->fline_win_vws =  alloc_fline_gtk_window_view();
    submenu_vws->tracer_win_vws = alloc_tracer_gtk_window_view();
    submenu_vws->mesh_win_vws =   alloc_mesh_window_view();
    return submenu_vws;
}

void dealloc_submenu_windows(struct submenu_windows *submenu_vws){
    dealloc_psf_gtk_window(submenu_vws->psf_win_vws);
    dealloc_fline_gtk_window(submenu_vws->fline_win_vws);
    dealloc_tracer_gtk_window(submenu_vws->tracer_win_vws);
    dealloc_mesh_window_view(submenu_vws->mesh_win_vws);
    free(submenu_vws);
    return;
};

/*
   Constract input windows
*/

void open_window_for_opened_file(int iflag_datatype,
                                 struct kemoviewer_gl_type *kemo_gl,
                                 struct submenu_windows *submenu_vws,
                                 struct evolution_gtk_menu *evo_gmenu,
                                 GtkWidget *main_window){
    init_psf_window(kemo_gl, submenu_vws->psf_win_vws,
                    evo_gmenu, main_window);
    init_tracer_window(kemo_gl, submenu_vws->tracer_win_vws,
                       evo_gmenu, main_window);
    init_fline_window(kemo_gl, submenu_vws->fline_win_vws,
                      evo_gmenu, main_window);
    init_mesh_window(kemo_gl, submenu_vws->mesh_win_vws, main_window);
    
    if(iflag_datatype == 0 || iflag_datatype == IFLAG_MESH){
        evo_gmenu->evo_step_vws->istart_evo = 1;
        evo_gmenu->evo_step_vws->iend_evo =   1;
    }else{
        evo_gmenu->evo_step_vws->istart_evo = kemo_gl->kemoview_data->istep_evo;
        evo_gmenu->evo_step_vws->iend_evo =   kemo_gl->kemoview_data->istep_evo;
    }
    set_evolution_step_menu(evo_gmenu->evo_step_vws);
    
    activate_evolution_menu(kemo_gl, evo_gmenu);
    draw_full_gl(kemo_gl);
    return;
};

int open_kemoviewer_file_glfw(struct kemoviewer_gl_type *kemo_gl,
                              struct kv_string *filename,
                              GtkWidget *main_window){
    struct kv_string *file_prefix = kemoview_alloc_kvstring();
    struct kv_string *stripped_ext = kemoview_alloc_kvstring();
	int iflag_datatype = kemoview_set_data_format_flag(filename, file_prefix, stripped_ext);
	
	printf("file name: %s\n", filename->string);
	printf("file_prefix %s\n", file_prefix->string);
	printf("stripped_ext %s\n", stripped_ext->string);
    kemoview_free_kvstring(stripped_ext);
    kemoview_free_kvstring(file_prefix);
	iflag_datatype = kemoview_open_data(filename, kemo_gl->kemoview_data);
	return iflag_datatype;
};

void save_kemoview_image_file(struct kemoviewer_gl_type *kemo_gl, 
                              struct kv_string *filename){
    int i_quilt;
    int iflag_quilt = kemoview_get_quilt_nums(kemo_gl->kemoview_data, ISET_QUILT_MODE);
    int npix_x = kemoview_get_view_integer(kemo_gl->kemoview_data, ISET_PIXEL_X);
    int npix_y = kemoview_get_view_integer(kemo_gl->kemoview_data, ISET_PIXEL_Y);
    unsigned char *image = kemoview_alloc_RGB_buffer_to_bmp(npix_x, npix_y);

    struct kv_string *stripped_ext = kemoview_alloc_kvstring();
    struct kv_string *file_prefix = kemoview_alloc_kvstring();
    
    kemoview_get_ext_from_file_name(filename, file_prefix, stripped_ext);
    int id_imagefmt_by_input = kemoview_set_image_file_format_id(stripped_ext);
    if(id_imagefmt_by_input < 0) {
        id_imagefmt_by_input = kemoview_get_view_integer(kemo_gl->kemoview_data,
                                                         IMAGE_FORMAT_FLAG);
        kemoview_free_kvstring(file_prefix);
        file_prefix = kemoview_init_kvstring_by_string(filename->string);
    };
    if(id_imagefmt_by_input == 0) return;
    kemoview_free_kvstring(filename);
    kemoview_free_kvstring(stripped_ext);
    
    printf("header: %s\n", file_prefix->string);
    if(iflag_quilt == 0){
        struct gl_texure_image *image_t = sel_draw_GLFW_buffer_to_rgb(kemo_gl);
        kemoview_write_window_to_file(id_imagefmt_by_input, file_prefix,
                                      image_t->nipxel_xy[0], image_t->nipxel_xy[1],
                                      image_t->texure_rgba);
        dealloc_kemoview_gl_texure(image_t);
    } else {
        int nimg_column = kemoview_get_quilt_nums(kemo_gl->kemoview_data,
                                                  ISET_QUILT_COLUMN);
        int nimg_raw =    kemoview_get_quilt_nums(kemo_gl->kemoview_data,
                                                  ISET_QUILT_RAW);
        unsigned char *quilt_image = kemoview_alloc_RGB_buffer_to_bmp((nimg_column * npix_x),
                                                                      (nimg_raw * npix_y));
        for(i_quilt=0;i_quilt<(nimg_column*nimg_raw);i_quilt++){
            draw_quilt(i_quilt, kemo_gl);
            kemoview_add_quilt_img(i_quilt, kemo_gl->kemoview_data,
                                   kemo_gl->kemo_VAOs, kemo_gl->kemo_shaders,
                                   quilt_image);
       };
        kemoview_write_window_to_file(id_imagefmt_by_input, file_prefix,
                                      (nimg_column * npix_x),
                                      (nimg_raw * npix_y), quilt_image);
        free(quilt_image);
        printf("quilt! %d x %d\n", nimg_column, nimg_raw);
        draw_full_gl(kemo_gl);
    }
    free(image);
    kemoview_free_kvstring(file_prefix);
    
    return;
};

static void kemoview_file_open_CB(GObject *source,
                                  GAsyncResult *result,
                                  gpointer data){
	GtkEntryBuffer *entry_buf = GTK_ENTRY_BUFFER(data);
	GtkEntryBuffer *full_path_buf = GTK_ENTRY_BUFFER(g_object_get_data(G_OBJECT(data), "full_path"));
    GtkWidget *main_window = GTK_WIDGET(g_object_get_data(G_OBJECT(data), "window"));
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(data), "kemoview_gl");
    struct submenu_windows *submenu_vws
            = (struct submenu_windows *)    g_object_get_data(G_OBJECT(data), "sub_menus");
    struct evolution_gtk_menu *evo_gmenu
            = (struct evolution_gtk_menu *) g_object_get_data(G_OBJECT(data), "tevo_menu");

    GFile *file = gfile_from_kemoview_open_dialog(GTK_FILE_DIALOG (source), result);
    
    if(!file) return;
    gtk_entry_buffer_set_text(full_path_buf, g_file_get_path(file), 
                              strlen(g_file_get_path(file))+1);
    gtk_entry_buffer_set_text(entry_buf, g_file_get_basename(file), 
                              strlen(g_file_get_basename(file))+1);
    struct kv_string *filename = kemoview_init_kvstring_by_string(g_file_get_path(file));
    int iflag_datatype = open_kemoviewer_file_glfw(kemo_gl, filename, main_window);
    open_window_for_opened_file(iflag_datatype,
                                kemo_gl,
                                submenu_vws,
                                evo_gmenu,
                                main_window);
    draw_full_gl(kemo_gl);
    
	kemoview_free_kvstring(filename);
    g_object_unref(file);
    return;
}

void kemoview_gtk4_read_file_select(struct kemoviewer_gl_type *kemo_gl,
                                    struct submenu_windows *submenu_vws,
                                    struct evolution_gtk_menu *evo_gmenu,
                                    GtkWidget *main_window,
                                    GtkEntryBuffer *full_path_buf){
	/* generate file selection widget*/
	GtkFileDialog *dialog = gtk_file_dialog_new();
    GtkFileFilter *filter = gtk_file_filter_new();
    GCancellable *cancellable = g_cancellable_new();
    g_cancellable_cancel(cancellable);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "sub_menus", (gpointer)   submenu_vws);
    g_object_set_data(G_OBJECT(entry_buf), "tevo_menu", (gpointer)   evo_gmenu);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "window", (gpointer)      main_window);
    g_object_set_data(G_OBJECT(entry_buf), "full_path", G_OBJECT(full_path_buf));
    gtk_file_dialog_open(dialog, main_window, cancellable, 
                         kemoview_file_open_CB, G_OBJECT(entry_buf));
    g_object_unref(filter);
    g_object_unref(cancellable);
	return;
}

static void kemoview_save_image_CB(GObject *source,
                                  GAsyncResult *result,
                                  gpointer data){
	GtkEntryBuffer *entry_buf = GTK_ENTRY_BUFFER(data);
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(data), "kemoview_gl");
    
    GFile *file = gfile_from_kemoview_save_dialog(GTK_FILE_DIALOG (source), result);
    
    if(!file) return;
    gtk_entry_buffer_set_text(entry_buf, g_file_get_basename(file), 
                              strlen(g_file_get_basename(file))+1);
    
    struct kv_string *filename = kemoview_init_kvstring_by_string(g_file_get_path(file));
    save_kemoview_image_file(kemo_gl, filename);
    kemoview_free_kvstring(filename);
    g_object_unref(file);
    return;
};

void kemoview_gtk4_save_image_select(struct kemoviewer_gl_type *kemo_gl, 
                                     GtkWidget *window){
	GtkFileDialog *dialog = gtk_file_dialog_new();
    GtkFileFilter *filter = gtk_file_filter_new();
    GCancellable *cancellable = g_cancellable_new();
    g_cancellable_cancel(cancellable);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    gtk_file_dialog_save(dialog, GTK_WINDOW(window), cancellable, 
                         kemoview_save_image_CB, entry_buf);
    g_object_unref(filter);
    g_object_unref(cancellable);
	return;
}
