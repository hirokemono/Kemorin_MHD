/***********************************************************************
 *  kemoview_gtk4_evo_step_menu.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_evo_step_menu.h"

static struct evolution_step_menu * alloc_evolution_step_menu(struct kemoviewer_gl_type *kemo_gl){
    struct evolution_step_menu *evo_step_vws;
    evo_step_vws = (struct evolution_step_menu *) malloc(sizeof(struct evolution_step_menu));
    if(evo_step_vws == NULL) {
        printf("malloc error for evolution_step_menu\n");
        exit(0);
    }
    
    evo_step_vws->istart_evo = 0;
	evo_step_vws->iend_evo =   0;
	evo_step_vws->inc_evo =    1;
	
    evo_step_vws->i_FPS = 30;
    
    kemoview_set_object_property_flags(0, TIME_LABEL_SWITCH,      kemo_gl->kemoview_data);
	kemoview_set_object_property_flags(0, FILE_STEP_LABEL_SWITCH, kemo_gl->kemoview_data);
	return evo_step_vws;
};

static void evo_start_step_CB(GtkWidget *entry, gpointer user_data)
{
	struct evolution_step_menu *evo_step_vws 
			= (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evolution");
	evo_step_vws->istart_evo = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
}
static void evo_end_step_CB(GtkWidget *entry, gpointer user_data)
{
	struct evolution_step_menu *evo_step_vws 
			= (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evolution");
	evo_step_vws->iend_evo = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
}
static void evo_increment_CB(GtkWidget *entry, gpointer user_data)
{
	struct evolution_step_menu *evo_step_vws 
			= (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evolution");
	evo_step_vws->inc_evo = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
}

static void evolution_movie_FPS_CB(GtkWidget *entry, gpointer user_data){
	struct evolution_step_menu *evo_step_vws 
			= (struct evolution_step_menu *) g_object_get_data(G_OBJECT(user_data), "evolution");
    evo_step_vws->i_FPS = (int) gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
/*    printf("FPS %d\n", evo_step_vws->i_FPS);*/
    return;
}

struct evolution_step_menu * init_evoluiton_menu_vbox(struct kemoviewer_gl_type *kemo_gl){
    struct evolution_step_menu *evo_step_vws = alloc_evolution_step_menu(kemo_gl);
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "evolution", (gpointer) evo_step_vws);
    
    
    GtkAdjustment *adj_evo_start = gtk_adjustment_new(evo_step_vws->istart_evo, 0, 1.0e30, 1, 1, 0.0);
    evo_step_vws->spin_evo_start = gtk_spin_button_new(GTK_ADJUSTMENT(adj_evo_start), 1, 0);
    gtk_spin_button_set_digits(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_start), 0);
    g_signal_connect(evo_step_vws->spin_evo_start, "value-changed", 
                     G_CALLBACK(evo_start_step_CB), G_OBJECT(entry_buf));
    
    GtkAdjustment *adj_evo_end = gtk_adjustment_new(evo_step_vws->iend_evo, 0.00, 1.0e30, 1, 1, 0.0);
    evo_step_vws->spin_evo_end = gtk_spin_button_new(GTK_ADJUSTMENT(adj_evo_end), 1, 0);
    gtk_spin_button_set_digits(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_end), 0);
    g_signal_connect(evo_step_vws->spin_evo_end, "value-changed",
                     G_CALLBACK(evo_end_step_CB), G_OBJECT(entry_buf));
    
    GtkAdjustment *adj_evo_increment = gtk_adjustment_new(evo_step_vws->inc_evo, 0, 1.0e30, 1, 1, 0.0);
    evo_step_vws->spin_evo_increment = gtk_spin_button_new(GTK_ADJUSTMENT(adj_evo_increment), 1, 0);
    gtk_spin_button_set_digits(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_increment), 0);
    g_signal_connect(evo_step_vws->spin_evo_increment, "value-changed", 
                     G_CALLBACK(evo_increment_CB), G_OBJECT(entry_buf));
    
    GtkAdjustment *adj_evo_FPS = gtk_adjustment_new(evo_step_vws->i_FPS, 1, 180, 1, 1, 0.0);
    evo_step_vws->spin_evo_FPS = gtk_spin_button_new(GTK_ADJUSTMENT(adj_evo_FPS), 0, 1);
    gtk_spin_button_set_digits(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_FPS), 0);
    g_signal_connect(G_OBJECT(evo_step_vws->spin_evo_FPS), "value-changed",
                     G_CALLBACK(evolution_movie_FPS_CB), G_OBJECT(entry_buf));
    
    evo_step_vws->grid_evo_step = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), gtk_label_new("Start step: "),    0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), evo_step_vws->spin_evo_start,     1, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), gtk_label_new("End step: "),      0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), evo_step_vws->spin_evo_end,       1, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), gtk_label_new("Increment: "),     0, 2, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), evo_step_vws->spin_evo_increment, 1, 2, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), gtk_label_new("FPS for movie: "), 0, 3, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_step_vws->grid_evo_step), evo_step_vws->spin_evo_FPS,       1, 3, 1, 1);
    return evo_step_vws;
};

void set_evolution_step_menu(struct evolution_step_menu *evo_step_vws){
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_start),    evo_step_vws->istart_evo);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_end),      evo_step_vws->iend_evo);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_increment), evo_step_vws->inc_evo);
    gtk_spin_button_set_value(GTK_SPIN_BUTTON(evo_step_vws->spin_evo_FPS),       evo_step_vws->i_FPS);
    return;
};

void dealloc_evolution_step_menu(struct evolution_step_menu *evo_step_vws){
    g_object_unref(evo_step_vws->spin_evo_start);
    g_object_unref(evo_step_vws->spin_evo_end);
    g_object_unref(evo_step_vws->spin_evo_increment);
    g_object_unref(evo_step_vws->spin_evo_FPS);
    
    g_object_unref(evo_step_vws->grid_evo_step);
    free(evo_step_vws);
    return;
};



/*    Switches for displays of evolution  */

static struct evolution_switch_menu * alloc_evolution_switchs(void){
    struct evolution_switch_menu *evo_switch_vws;
    evo_switch_vws = (struct evolution_switch_menu *) malloc(sizeof(struct evolution_switch_menu));
    if(evo_switch_vws == NULL) {
        printf("malloc error for evolution_switch_menu\n");
        exit(0);
    }
	return evo_switch_vws;
};


static void draw_time_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(data), "kemoview_gl");
    int iflag = gtk_switch_get_state(GTK_SWITCH(switch_bar));
    kemoview_set_object_property_flags(TIME_LABEL_SWITCH, iflag,
                                       kemo_gl->kemoview_data);
    
    draw_full_gl(kemo_gl);
	return;
};

static void draw_fileindex_switch_CB(GObject *switch_bar, GParamSpec *pspec, gpointer data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(data), "kemoview_gl");
    int iflag = gtk_switch_get_state(GTK_SWITCH(switch_bar));
    kemoview_set_object_property_flags(FILE_STEP_LABEL_SWITCH, iflag,
                                       kemo_gl->kemoview_data);
	
    draw_full_gl(kemo_gl);
	return;
};


struct evolution_switch_menu * init_evoluiton_switch_grid(struct kemoviewer_gl_type *kemo_gl){
    struct evolution_switch_menu *evo_switch_vws = alloc_evolution_switchs();
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    
    evo_switch_vws->switch_timelabel = gtk_switch_new();
    g_signal_connect(G_OBJECT(evo_switch_vws->switch_timelabel), "notify::active",
                     G_CALLBACK(draw_time_switch_CB), G_OBJECT(entry_buf));
    
    evo_switch_vws->switch_fileindex = gtk_switch_new();
    g_signal_connect(G_OBJECT(evo_switch_vws->switch_fileindex), "notify::active",
                     G_CALLBACK(draw_fileindex_switch_CB), G_OBJECT(entry_buf));
    
    evo_switch_vws->grid_evo_switch = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(evo_switch_vws->grid_evo_switch),
                    gtk_label_new("Draw time: "),      0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_switch_vws->grid_evo_switch), 
                    evo_switch_vws->switch_timelabel,  1, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_switch_vws->grid_evo_switch), 
                    gtk_label_new("Draw file step: "), 0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(evo_switch_vws->grid_evo_switch), 
                    evo_switch_vws->switch_fileindex,  1, 1, 1, 1);
    
    return evo_switch_vws;
}

void set_evolution_switchs(struct kemoviewer_gl_type *kemo_gl,
                           struct evolution_switch_menu *evo_switch_vws){
    if(kemoview_get_object_property_flags(kemo_gl->kemoview_data, TIME_LABEL_SWITCH) == 0){
        gtk_switch_set_active(GTK_SWITCH(evo_switch_vws->switch_timelabel), FALSE);
    } else {
        gtk_switch_set_active(GTK_SWITCH(evo_switch_vws->switch_timelabel), TRUE);
    };
    if(kemoview_get_object_property_flags(kemo_gl->kemoview_data, FILE_STEP_LABEL_SWITCH) == 0){
        gtk_switch_set_active(GTK_SWITCH(evo_switch_vws->switch_fileindex), FALSE);
    } else {
        gtk_switch_set_active(GTK_SWITCH(evo_switch_vws->switch_fileindex), TRUE);
    };
    return;
};

void dealloc_evolution_switchs(struct evolution_switch_menu *evo_switch_vws){
    g_object_unref(evo_switch_vws->switch_timelabel);
    g_object_unref(evo_switch_vws->switch_fileindex);
    g_object_unref(evo_switch_vws->grid_evo_switch);
    free(evo_switch_vws);
    return;
};
