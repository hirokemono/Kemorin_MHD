/***********************************************************************
 *  kemoview_gtk4_menu_button.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_menu_button.h"

/*
static void prefWindowclose_CB(GtkWidget *widget, gpointer user_data)
{
//    GtkWidget *pref_window = widget;
//    gtk_widget_set_sensitive(menu_item, TRUE);
    printf("Close preference\n");
//    gtk_window_destroy(GTK_WINDOW(pref_window));
};

static void prefWindowfocus_CB(GtkWidget *widget, gpointer user_data){
    GtkWidget *pref_window = widget;
    if (gtk_window_is_active(GTK_WINDOW(pref_window))) {
        glfwMakeContextCurrent(NULL);
        g_print("preference window gets active focus.\n");
    } else {
//        draw_full_gl(kemo_gl);
//        glfwMakeContextCurrent(glfw_win);
        g_print("preference window lost active focus.\n");
    }
    return;
}
*/
static void preference_CB(GSimpleAction *simple,
                          GVariant      *parameter,
                          gpointer       user_data){
    GtkWidget *main_window = GTK_WIDGET(g_object_get_data(G_OBJECT(user_data), "parent_win"));
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    struct preference_window *pref_gmenu
            = (struct preference_window *) g_object_get_data(G_OBJECT(user_data), "preference_win");
    
    init_preference_window(kemo_gl, main_window, pref_gmenu);
    return;
}


/*
static void new_callback (GSimpleAction *simple,
                          GVariant      *parameter,
                          gpointer       user_data){
  g_print ("You clicked \"New\"\n");
}

static void quit_callback (GSimpleAction *simple,
                           GVariant      *parameter,
                           gpointer       user_data){
    GApplication *application = user_data;
    g_application_quit (application);
}
*/

GtkWidget *make_gtk_menu_button(struct kemoviewer_gl_type *kemo_gl,
                                GtkWidget *main_window,
                                struct preference_window *pref_gmenu){
    GMenu *menu_model = g_menu_new();
    g_menu_append(menu_model, "Preferences...", "win.pref");
//    g_menu_append(menu_model, "Open",           "app.open");
//    g_menu_append(menu_model, "Save Image",     "app.save");
//    g_menu_append(menu_model, "Quit",           "app.quit");
    
    GtkWidget *menu_button = gtk_menu_button_new();
    gtk_widget_set_size_request(menu_button, 48, 35);
    gtk_menu_button_set_menu_model(GTK_MENU_BUTTON(menu_button), G_MENU_MODEL(menu_model));
    gtk_menu_button_set_direction(GTK_MENU_BUTTON(menu_button), GTK_ARROW_DOWN);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl",    (gpointer) kemo_gl);
    g_object_set_data(G_OBJECT(entry_buf), "parent_win",     (gpointer) main_window);
    g_object_set_data(G_OBJECT(entry_buf), "preference_win", (gpointer) pref_gmenu);
    
    GSimpleAction *pref_action = g_simple_action_new("pref", NULL);
    g_signal_connect(pref_action, "activate", 
                     G_CALLBACK (preference_CB), G_OBJECT(entry_buf));
    g_action_map_add_action(G_ACTION_MAP(main_window), G_ACTION(pref_action));
    
    
//    GSimpleAction *pref_action = g_simple_action_new("pref", NULL);
//    g_signal_connect(pref_action, "preference", G_CALLBACK(preference_CB),
//                     GTK_WINDOW (window));
//    g_action_map_add_action (G_ACTION_MAP (window), G_ACTION (pref_action));

    
    
    GtkWidget *menuGrid = gtk_grid_new();
    gtk_grid_attach(GTK_GRID (menuGrid), menu_button, 1, 1, 1, 1);
    
    return menuGrid;
}
