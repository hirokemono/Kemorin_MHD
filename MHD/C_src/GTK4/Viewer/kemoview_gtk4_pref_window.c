/***********************************************************************
 *  kemoview_gtk4_pref_window.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_pref_window.h"

struct preference_window * alloc_preference_window(void){
    struct preference_window *pref_gmenu;
    pref_gmenu = (struct preference_window *) malloc(sizeof(struct preference_window));
    if (pref_gmenu == NULL) {
        printf("malloc error for preference_window\n");
        exit(0);
    }
    return pref_gmenu;
};

void dealloc_preference_window(struct preference_window *pref_gmenu){
    free(pref_gmenu);
    return;
};

static gboolean dummy_close_CB(GtkWidget *widget, GdkEvent *event, gpointer data){
    struct preference_window *pref_gmenu = (struct preference_window *) data;
    gtk_window_destroy(GTK_WINDOW(widget));
    g_object_unref(widget);
    dealloc_preference_view(pref_gmenu->pref_vws);
    return TRUE; 
}

void init_preference_window(struct kemoviewer_gl_type *kemo_gl,
                            GtkWidget *main_window,
                            struct preference_window *pref_gmenu){
    
    pref_gmenu->pref_window = gtk_window_new();
    gtk_window_set_title(GTK_WINDOW(pref_gmenu->pref_window), "Preferences");
    gtk_widget_set_size_request(pref_gmenu->pref_window, 450, -1);
    
    g_signal_connect(pref_gmenu->pref_window, "close-request",
                     G_CALLBACK(dummy_close_CB), (gpointer) pref_gmenu);
    
    pref_gmenu->pref_vws = init_preference_scrollbox(kemo_gl, 
                                                     pref_gmenu->pref_window,
                                                     main_window);
    set_preference_vbox(kemo_gl, pref_gmenu->pref_vws);
    
    gtk_widget_set_margin_top(pref_gmenu->pref_vws->scroll_pref,    5);
    gtk_widget_set_margin_bottom(pref_gmenu->pref_vws->scroll_pref, 5);
    gtk_widget_set_margin_start(pref_gmenu->pref_vws->scroll_pref,  5);
    gtk_widget_set_margin_end(pref_gmenu->pref_vws->scroll_pref,    5);
    
    gtk_window_set_child(GTK_WINDOW(pref_gmenu->pref_window), 
                         pref_gmenu->pref_vws->scroll_pref);
    gtk_widget_set_visible(pref_gmenu->pref_window, TRUE);
    return;
}

