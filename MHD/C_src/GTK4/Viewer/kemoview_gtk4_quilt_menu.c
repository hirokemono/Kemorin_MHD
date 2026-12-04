/***************************************************************
 *  kemoview_gtk4_quilt_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on 12/03/04.
 *  Copyright 2012 Dept. of Earth and Planetary Science, UC Berkeley. All rights reserved.
 *
 ***************************************************************/

#include "kemoview_gtk4_quilt_menu.h"

struct quilt_gtk_menu * alloc_quilt_menu_box(void){
    struct quilt_gtk_menu *quilt_gmenu
            = (struct quilt_gtk_menu *)  malloc(sizeof(struct quilt_gtk_menu));
    if(quilt_gmenu == NULL) {
        printf("malloc error for quilt_gtk_menu \n");
        exit(0);
    }
    
    quilt_gmenu->id_fmt_quilt = 0;
    
    quilt_gmenu->num_column =  9;
    quilt_gmenu->num_raw =     5;
    quilt_gmenu->FoculPoint =  9.5;
    quilt_gmenu->eyeAngle =   35.0;
    return quilt_gmenu;
};

static void set_quilt_switch_sensitivity(int iflag_quilt,
                                         struct kemoviewer_type *kemo_sgl,
                                         struct quilt_gtk_menu *quilt_gmenu,
                                         struct view_widgets *view_menu){
    if(kemoview_get_quilt_nums(kemo_sgl, ISET_QUILT_MODE) > 0){
        gtk_widget_set_sensitive(quilt_gmenu->quiltView_Button, TRUE);
        gtk_widget_set_sensitive(quilt_gmenu->column_hbox, TRUE);
        gtk_widget_set_sensitive(quilt_gmenu->raw_hbox, TRUE);
        gtk_widget_set_sensitive(view_menu->stereo_menu->frame_stereo, TRUE);
        printf("Quilt turns on %p \n", view_menu->stereo_menu->frame_stereo);
    }else{
        gtk_widget_set_sensitive(quilt_gmenu->quiltView_Button, FALSE);
        gtk_widget_set_sensitive(quilt_gmenu->column_hbox, FALSE);
        gtk_widget_set_sensitive(quilt_gmenu->raw_hbox, FALSE);
        gtk_widget_set_sensitive(view_menu->stereo_menu->frame_stereo, FALSE);
    };
    return;
}

static void quilt_switch_CB(GObject *switch_bar,
                            GParamSpec *pspec,
                            gpointer user_data){
    struct quilt_gtk_menu *quilt_gmenu
            = (struct quilt_gtk_menu *) g_object_get_data(G_OBJECT(user_data),  "quilt");
    struct view_widgets *view_menu
            = (struct view_widgets *) g_object_get_data(G_OBJECT(user_data),  "viewmat");
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    
    int istate = gtk_switch_get_state(GTK_SWITCH(switch_bar));
    kemoview_set_quilt_nums(ISET_QUILT_MODE, istate, kemo_gl->kemoview_data);
    int iflag_quilt = kemoview_get_quilt_nums(kemo_gl->kemoview_data, ISET_QUILT_MODE);
    if(iflag_quilt > 0){
        kemoview_set_quilt_nums(ISET_QUILT_RAW, quilt_gmenu->num_raw, 
                                kemo_gl->kemoview_data);
        kemoview_set_quilt_nums(ISET_QUILT_COLUMN, quilt_gmenu->num_column, 
                                kemo_gl->kemoview_data);
        kemoview_set_stereo_parameter(ISET_FOCUS, quilt_gmenu->FoculPoint, 
                                      kemo_gl->kemoview_data);
        kemoview_set_stereo_parameter(ISET_EYEAGL, quilt_gmenu->eyeAngle, 
                                      kemo_gl->kemoview_data);
        quilt_gmenu->eyeRatio = kemoview_get_view_parameter(kemo_gl->kemoview_data, 
                                                            ISET_EYESEP, 0);
        
        gtk_spin_button_set_value(GTK_SPIN_BUTTON(quilt_gmenu->spin_num_column),
                                  quilt_gmenu->num_column);
        gtk_spin_button_set_value(GTK_SPIN_BUTTON(quilt_gmenu->spin_num_raw),
                                  quilt_gmenu->num_raw);
        
        gtk_spin_button_set_value(GTK_SPIN_BUTTON(view_menu->stereo_menu->spin_eye_sep), 
                                  quilt_gmenu->FoculPoint);
        gtk_spin_button_set_value(GTK_SPIN_BUTTON(view_menu->stereo_menu->spin_eye_sep), 
                                  quilt_gmenu->eyeRatio);
        gtk_spin_button_set_value(GTK_SPIN_BUTTON(view_menu->stereo_menu->spin_sep_angle), 
                                  quilt_gmenu->eyeAngle);
    }
    set_quilt_switch_sensitivity(iflag_quilt, kemo_gl->kemoview_data, 
                                 quilt_gmenu, view_menu);
    return;
}

static void quilt_preview_CB(GtkButton *button, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    int i_quilt;
    if(kemoview_get_quilt_nums(kemo_gl->kemoview_data, ISET_QUILT_MODE) == 0) return;
    
    int num_step = kemoview_get_quilt_nums(kemo_gl->kemoview_data, ISET_QUILT_NUM);
    for (i_quilt=0;i_quilt<num_step; i_quilt++){
        kemoview_set_view_integer(ISET_ROTATE_AXIS, IONE, kemo_gl->kemoview_data);
        kemoview_set_view_integer(ISET_ROTATE_INCREMENT, IZERO, kemo_gl->kemoview_data);
        draw_quilt(i_quilt, kemo_gl);
    }
    draw_full_gl(kemo_gl);
    return;
};

static void num_quilt_column_CB(GtkWidget *entry, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    int gtk_intvalue = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
    kemoview_set_quilt_nums(ISET_QUILT_COLUMN, gtk_intvalue, kemo_gl->kemoview_data);
    return;
};

static void num_quilt_raw_CB(GtkWidget *entry, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    
    int gtk_intvalue = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
    kemoview_set_quilt_nums(ISET_QUILT_RAW, gtk_intvalue, kemo_gl->kemoview_data);
    return;
};


struct quilt_gtk_menu * init_quilt_menu_expander(struct kemoviewer_gl_type *kemo_gl,
                                                 struct view_widgets *view_menu,
                                                 GtkWidget *window){
    struct quilt_gtk_menu *quilt_gmenu = alloc_quilt_menu_box();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "parent", (gpointer) window);
    g_object_set_data(G_OBJECT(entry_buf), "quilt", (gpointer) quilt_gmenu);
    g_object_set_data(G_OBJECT(entry_buf), "viewmat", (gpointer) view_menu);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    
    quilt_gmenu->adj_num_column = gtk_adjustment_new(quilt_gmenu->num_column, 1, 30, 1, 1, 0.0);
    quilt_gmenu->spin_num_column = gtk_spin_button_new(GTK_ADJUSTMENT(quilt_gmenu->adj_num_column), 0, 0);
    g_signal_connect(quilt_gmenu->spin_num_column, "value-changed",
                     G_CALLBACK(num_quilt_column_CB), G_OBJECT(entry_buf));
    
    quilt_gmenu->adj_num_raw = gtk_adjustment_new(quilt_gmenu->num_raw, 1, 30, 1, 1, 0.0);
    quilt_gmenu->spin_num_raw = gtk_spin_button_new(GTK_ADJUSTMENT(quilt_gmenu->adj_num_raw), 0, 0);
    g_signal_connect(quilt_gmenu->spin_num_raw, "value-changed",
                     G_CALLBACK(num_quilt_raw_CB), G_OBJECT(entry_buf));
    
    
    quilt_gmenu->quiltOn_Switch = gtk_switch_new();
    int iflag = kemoview_get_quilt_nums(kemo_gl->kemoview_data, ISET_QUILT_MODE);
    gtk_switch_set_state(GTK_SWITCH(quilt_gmenu->quiltOn_Switch), iflag);
    g_signal_connect(G_OBJECT(quilt_gmenu->quiltOn_Switch), "notify::active",
                     G_CALLBACK(quilt_switch_CB), G_OBJECT(entry_buf));
    
    quilt_gmenu->quiltView_Button = gtk_button_new_with_label("Preview");
    g_signal_connect(G_OBJECT(quilt_gmenu->quiltView_Button), "clicked", 
                     G_CALLBACK(quilt_preview_CB), G_OBJECT(entry_buf));
    
    quilt_gmenu->column_hbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(quilt_gmenu->column_hbox), gtk_label_new("Num. of Columns: "));
    gtk_box_append(GTK_BOX(quilt_gmenu->column_hbox), quilt_gmenu->spin_num_column);
    
    
    
    quilt_gmenu->raw_hbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(quilt_gmenu->raw_hbox), gtk_label_new("Num. of Columns: "));
    gtk_box_append(GTK_BOX(quilt_gmenu->raw_hbox), quilt_gmenu->spin_num_raw);
    
    
    quilt_gmenu->hbox_quilt_switch = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    g_object_set_data(G_OBJECT(quilt_gmenu->quiltOn_Switch),
                      "parent", (gpointer) quilt_gmenu);
    
    gtk_box_append(GTK_BOX(quilt_gmenu->hbox_quilt_switch), gtk_label_new("Quilt mode: "));
    gtk_box_append(GTK_BOX(quilt_gmenu->hbox_quilt_switch), quilt_gmenu->quiltOn_Switch);
    
    quilt_gmenu->vbox_quilt_switch = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
	gtk_box_append(GTK_BOX(quilt_gmenu->vbox_quilt_switch), quilt_gmenu->hbox_quilt_switch);
    
    quilt_gmenu->hbox_quilt_preview = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 10);
    gtk_box_append(GTK_BOX(quilt_gmenu->hbox_quilt_preview),
                   quilt_gmenu->vbox_quilt_switch);
    gtk_box_append(GTK_BOX(quilt_gmenu->hbox_quilt_preview),
                   quilt_gmenu->quiltView_Button);
    
    quilt_gmenu->quilt_box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 0);
    gtk_box_append(GTK_BOX(quilt_gmenu->quilt_box), quilt_gmenu->hbox_quilt_preview);
    gtk_box_append(GTK_BOX(quilt_gmenu->quilt_box), quilt_gmenu->column_hbox);
    gtk_box_append(GTK_BOX(quilt_gmenu->quilt_box), quilt_gmenu->raw_hbox);
    
    quilt_gmenu->frame_quilt = wrap_into_scroll_expansion_gtk4("Quilt", 240, 160, window,
                                                               quilt_gmenu->quilt_box);
    return quilt_gmenu;
}

void set_quilt_gtk_menu(struct kemoviewer_gl_type *kemo_gl,
                        struct view_widgets *view_menu,
                        struct quilt_gtk_menu *quilt_gmenu){
    set_quilt_switch_sensitivity(kemoview_get_quilt_nums(kemo_gl->kemoview_data, ISET_QUILT_MODE),
                                 kemo_gl->kemoview_data, quilt_gmenu, view_menu);
};

void dealloc_quilt_gtk_menu(struct quilt_gtk_menu *quilt_gmenu){
    g_object_unref(quilt_gmenu->frame_quilt);
    
    g_object_unref(quilt_gmenu->quilt_box);
    g_object_unref(quilt_gmenu->vbox_quilt_switch);
    g_object_unref(quilt_gmenu->hbox_quilt_switch);
    g_object_unref(quilt_gmenu->hbox_quilt_preview);
    g_object_unref(quilt_gmenu->raw_hbox);
    g_object_unref(quilt_gmenu->column_hbox);
    
    g_object_unref(quilt_gmenu->quiltOn_Switch);
    g_object_unref(quilt_gmenu->quiltView_Button);
    
    g_object_unref(quilt_gmenu->combobox_rotation_dir);
    g_object_unref(quilt_gmenu->adj_num_column);
    g_object_unref(quilt_gmenu->adj_num_raw);
    g_object_unref(quilt_gmenu->spin_num_column);
    g_object_unref(quilt_gmenu->spin_num_raw);
    
    free(quilt_gmenu);
    return;
};
