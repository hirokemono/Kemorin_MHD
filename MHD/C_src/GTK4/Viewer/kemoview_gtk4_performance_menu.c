/***********************************************************************
 *
 *  kemoview_gtk4_performance_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_performance_menu.h"

const int num_rotation =   2;
const int iaxis_rotation = 3;
const int increment_deg =  2;

static struct num_threads_menu * alloc_num_threads_menu(void){
    struct num_threads_menu *num_threads_vws;
    num_threads_vws = (struct num_threads_menu *) malloc(sizeof(struct num_threads_menu));
    if (num_threads_vws == NULL) {
        printf("malloc error for num_threads_menu \n");
        exit(0);
    }
    return num_threads_vws;
};

static struct FPS_test_menu * alloc_FPS_test_menu(void){
    struct FPS_test_menu *FPS_test_vws;
    FPS_test_vws = (struct FPS_test_menu *) malloc(sizeof(struct FPS_test_menu));
    if (FPS_test_vws == NULL) {
        printf("malloc error for FPS_test_menu \n");
        exit(0);
    }
    return FPS_test_vws;
};


static void NumThreadsChange_CB(GtkWidget *entry, gpointer data)
{
    struct kemoviewer_gl_type *kemo_gl = (struct kemoviewer_gl_type *) data;
    int ivalue = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
    kemoview_set_number_of_threads(ivalue, kemo_gl->kemoview_data);
    draw_full_gl(kemo_gl);
    return;
}

struct num_threads_menu * init_num_threads_menu(struct kemoviewer_gl_type *kemo_gl){
    struct num_threads_menu *num_threads_vws = alloc_num_threads_menu();
    
    int current_int = kemoview_get_number_of_threads(kemo_gl->kemoview_data);
    GtkAdjustment *adj_t = gtk_adjustment_new(current_int, 1, 256, 1, 1, 0.0);
    num_threads_vws->spin_threads = gtk_spin_button_new(GTK_ADJUSTMENT(adj_t),0,2);
    g_signal_connect(num_threads_vws->spin_threads, "value-changed",
                     G_CALLBACK(NumThreadsChange_CB), (gpointer) kemo_gl);
    
    GtkWidget *nthread_hbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0);
    gtk_box_append(GTK_BOX(nthread_hbox), gtk_label_new("# of threads:  "));
    gtk_box_append(GTK_BOX(nthread_hbox), num_threads_vws->spin_threads);
    num_threads_vws->frame_NumThread = wrap_into_frame_gtk4("Thread parameter", nthread_hbox);
    return num_threads_vws;
}

void set_num_threads_menu(struct kemoviewer_gl_type *kemo_gl,
                          struct num_threads_menu *num_threads_vws){
    int current_int = kemoview_get_number_of_threads(kemo_gl->kemoview_data);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(num_threads_vws->spin_threads),
                              (double) current_int);
    return;
};

void dealloc_num_threads_menu(struct num_threads_menu *num_threads_vws){
    g_object_unref(num_threads_vws->spin_threads);
    g_object_unref(num_threads_vws->frame_NumThread);
    free(num_threads_vws);
    return;
};
;


static void write_frame_rate_result(float AverageFPS, GtkEntryBuffer *fps_entry_buf){
    gchar text_AverageFPS[25];
    sprintf(text_AverageFPS, "%f", AverageFPS);
    gtk_entry_buffer_set_text(fps_entry_buf, text_AverageFPS, 
                              strlen(text_AverageFPS)+1);
    return;
};

static void rot_FPS_view_CB(GtkButton *button, gpointer user_data){
    GtkEntryBuffer *fps_entry_buf = GTK_ENTRY_BUFFER(user_data);
    GtkWidget *window
            = GTK_WIDGET(g_object_get_data(G_OBJECT(user_data), "parent"));
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    gtk_window_set_focus(GTK_WINDOW(window), NULL);
    float AverageFPS = (float) draw_rotate_views(kemo_gl,
                                                 iaxis_rotation, 
                                                 increment_deg,
                                                 num_rotation);
    write_frame_rate_result(AverageFPS, fps_entry_buf);
    return;
};

struct FPS_test_menu * init_FPS_test_menu_frame(struct kemoviewer_gl_type *kemo_gl,
                                                GtkWidget *window){
    struct FPS_test_menu *FPS_test_vws = alloc_FPS_test_menu();
    
    
    FPS_test_vws->fps_entry_buf = gtk_entry_buffer_new("0.0", -1);
    g_object_set_data(G_OBJECT(FPS_test_vws->fps_entry_buf), "parent", (gpointer) window);
    g_object_set_data(G_OBJECT(FPS_test_vws->fps_entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    
    FPS_test_vws->fpsTextBox = gtk_entry_new_with_buffer(FPS_test_vws->fps_entry_buf);
    gtk_editable_set_width_chars(GTK_EDITABLE(FPS_test_vws->fpsTextBox), 12);

    FPS_test_vws->fpsButton = gtk_button_new_with_label("Start FPS test");
    g_signal_connect(G_OBJECT(FPS_test_vws->fpsButton), "clicked",
                     G_CALLBACK(rot_FPS_view_CB), (gpointer) FPS_test_vws->fps_entry_buf);

    GtkWidget * FPStest_hbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(FPStest_hbox), gtk_label_new("Average FPS:"));
    gtk_box_append(GTK_BOX(FPStest_hbox), FPS_test_vws->fpsTextBox);
    
    GtkWidget * FPStest_vbox = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(FPStest_vbox), FPStest_hbox);
    gtk_box_append(GTK_BOX(FPStest_vbox), FPS_test_vws->fpsButton);
    
    FPS_test_vws->frame_FPStest = wrap_into_frame_gtk4("FPS test", FPStest_vbox);
    return FPS_test_vws;
}

void set_FPS_test_menu(struct kemoviewer_gl_type *kemo_gl,
                       struct FPS_test_menu *FPS_test_vws){
    write_frame_rate_result(ZERO, FPS_test_vws->fps_entry_buf);
    return;
};

void dealloc_FPS_test_menu(struct FPS_test_menu *FPS_test_vws){
    g_object_unref(FPS_test_vws->fps_entry_buf);
    g_object_unref(FPS_test_vws->fpsTextBox);
    g_object_unref(FPS_test_vws->fpsButton);
    g_object_unref(FPS_test_vws->frame_FPStest);
    free(FPS_test_vws);
    return;
};
;
