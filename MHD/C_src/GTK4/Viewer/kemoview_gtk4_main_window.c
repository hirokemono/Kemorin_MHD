/***********************************************************************
 *  kemoview_gtk4_main_window.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_main_window.h"


struct kemoviewer_gtk_views * alloc_kemoviewer_gtk_views(struct kemoviewer_type *kemoviewer_data){
    struct kemoviewer_gtk_views *mbot;
    mbot = (struct kemoviewer_gtk_views *) malloc(sizeof(struct kemoviewer_gtk_views));
    if (mbot == NULL) {
        printf("malloc error for kemoviewer_gtk_views\n");
        exit(0);
    }
    mbot->submenu_vws =    alloc_submenu_windows();
    mbot->pref_gmenu =     alloc_preference_window();
    return mbot;
};

void dealloc_kemoviewer_gtk_views(struct kemoviewer_gtk_views *mbot){
    dealloc_submenu_windows(mbot->submenu_vws);
    dealloc_preference_window(mbot->pref_gmenu);
    dealloc_main_menu_views(mbot->menu_vws);

    g_object_unref(mbot->quitButton);
    g_object_unref(mbot->box_open);
    g_object_unref(mbot->box_save);
    g_object_unref(mbot->box_toplevel);
    g_object_unref(mbot->gtk_window);
    free(mbot);
    return;
};


static void open_file_CB(GtkButton *button, gpointer user_data){
    GtkWidget *main_window = GTK_WIDGET(g_object_get_data(user_data, "window"));
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    struct main_menu_views *menu_vws
            = (struct main_menu_views *) g_object_get_data(G_OBJECT(user_data),    "main_menus");
    struct submenu_windows *submenu_vws
            = (struct submenu_windows *) g_object_get_data(G_OBJECT(user_data),    "sub_menus");

    GtkEntryBuffer *full_path_buf = gtk_entry_buffer_new("", -1);
    kemoview_gtk4_read_file_select(kemo_gl,
                                   submenu_vws,
                                   menu_vws->evo_gmenu,
                                   main_window,
                                   full_path_buf);
    return;
}

static void gtkCopyToClipboard_CB(GtkButton *button, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    struct gl_texure_image *render_image = sel_draw_GLFW_anaglyph_to_rgb(kemo_gl);
    
    struct gl_texure_image *fliped_img = alloc_kemoview_gl_texure();
    alloc_draw_psf_texture(render_image->nipxel_xy[0],
                           render_image->nipxel_xy[1],
                           fliped_img);
    flip_gl_bitmap(render_image->nipxel_xy[0], render_image->nipxel_xy[1],
                   render_image->texure_rgba, fliped_img->texure_rgba);
    
    unsigned int isize = render_image->nipxel_xy[0]*render_image->nipxel_xy[0] * 8 * 3;
    GBytes *bytes = g_bytes_new_static(fliped_img->texure_rgba, isize);
    GdkTexture *texture;
    texture = gdk_memory_texture_new (render_image->nipxel_xy[0],
                                      render_image->nipxel_xy[1],
                                      GDK_MEMORY_B8G8R8,
                                      bytes,
                                      (3*render_image->nipxel_xy[0]));
    
    
    GdkClipboard *clipboard = gtk_widget_get_clipboard (GTK_WIDGET (button));
    gdk_clipboard_set(clipboard, GDK_TYPE_TEXTURE, texture);
    g_bytes_unref(bytes);
    g_object_unref(texture);
    dealloc_kemoview_gl_texure(fliped_img);
    dealloc_kemoview_gl_texure(render_image);
    return;
}

static void image_save_CB(GtkButton *button, gpointer user_data){
    GtkWidget *window = GTK_WIDGET(g_object_get_data(user_data, "window"));
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    kemoview_gtk4_save_image_select(kemo_gl, window);
    return;
};


static void make_gtk4_open_file_box(struct kemoviewer_gl_type *kemo_gl,
                                    GtkWidget *main_window,
                                    struct kemoviewer_gtk_views *mbot){
    printf("main_window aho %p\n", main_window);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    GtkWidget *entry_file = gtk_entry_new_with_buffer(entry_buf);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "window", (gpointer) main_window);
    g_object_set_data(G_OBJECT(entry_buf), "main_menus", (gpointer)  mbot->menu_vws);
    g_object_set_data(G_OBJECT(entry_buf), "sub_menus", (gpointer)   mbot->submenu_vws);

    GtkWidget *menuGrid = make_gtk_menu_button(kemo_gl,
                                               main_window,
                                               mbot->pref_gmenu);
    
    GtkWidget *open_Button = gtk_button_new_with_label("Open...");
    g_signal_connect(G_OBJECT(open_Button), "clicked",
                     G_CALLBACK(open_file_CB), (gpointer) entry_buf);
    
    mbot->box_open = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(mbot->box_open), menuGrid);
    gtk_box_append(GTK_BOX(mbot->box_open), gtk_label_new("File: "));
    gtk_box_append(GTK_BOX(mbot->box_open), entry_file);
    gtk_box_append(GTK_BOX(mbot->box_open), open_Button);
    return;
}


static GtkWidget * make_gtk4_save_file_box(GtkWidget *quitButton,
                                           GtkWidget *main_window,
                                           struct kemoviewer_gl_type *kemo_gl){
    GtkWidget *savebox;
    GtkEntryBuffer *entry_buf_save_file = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf_save_file), "kemoview_gl", (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf_save_file), "window", (gpointer) main_window);
    
    GtkWidget *imageSave_Button = gtk_button_new_with_label("Save Image...");
    g_signal_connect(G_OBJECT(imageSave_Button), "clicked",
                     G_CALLBACK(image_save_CB), (gpointer) entry_buf_save_file);
    
    GtkEntryBuffer *entry_buf_Copy = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf_Copy), "kemoview_gl", (gpointer) kemo_gl);
    GtkWidget *copyButton = gtk_button_new_with_label("Copy");
    g_signal_connect(G_OBJECT(copyButton), "clicked",
                     G_CALLBACK(gtkCopyToClipboard_CB), entry_buf_Copy);
    
    savebox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(savebox), imageSave_Button);
    gtk_box_append(GTK_BOX(savebox), copyButton);
    gtk_box_append(GTK_BOX(savebox), quitButton);
    return savebox;
};

void make_gtk4_main_menu(struct kemoviewer_gl_type *kemo_gl,
                         struct kemoviewer_gtk_views *mbot){
    mbot->menu_vws = make_gtk4_main_menu_box(kemo_gl, mbot->gtk_window);
    mbot->box_save = make_gtk4_save_file_box(mbot->quitButton,
                                             mbot->gtk_window,
                                             kemo_gl);
    make_gtk4_open_file_box(kemo_gl, mbot->gtk_window, mbot);

    set_gtk4_main_menu_box(kemo_gl, mbot->menu_vws, mbot->gtk_window);
    
    mbot->box_toplevel = gtk_box_new(GTK_ORIENTATION_VERTICAL, 10);
    gtk_widget_set_margin_top(mbot->box_toplevel,    5);
    gtk_widget_set_margin_bottom(mbot->box_toplevel, 5);
    gtk_widget_set_margin_start(mbot->box_toplevel,  5);
    gtk_widget_set_margin_end(mbot->box_toplevel,    5);
    
    gtk_box_append(GTK_BOX(mbot->box_toplevel), mbot->box_open);
    gtk_box_append(GTK_BOX(mbot->box_toplevel), mbot->box_save);
    gtk_box_append(GTK_BOX(mbot->box_toplevel), mbot->menu_vws->box_main_menu);
    return;
};
