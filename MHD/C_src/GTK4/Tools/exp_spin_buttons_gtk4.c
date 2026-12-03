/***********************************************************************
 *  exp_spin_buttons_gtk4.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "exp_spin_buttons_gtk4.h"

static struct exp_spin_views * alloc_exp_spin_views(void){
    struct exp_spin_views *exp_spin_vws;
    exp_spin_vws = (struct exp_spin_views *) malloc(sizeof(struct exp_spin_views));
    if (exp_spin_vws == NULL) {
        printf("malloc error for exp_spin_views \n");
        exit(0);
    }
    return exp_spin_vws;
};

static void change_exp_value_CB(GtkWidget *entry, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    void *(*set_exp_func)(double value, int i_digit, struct kemoviewer_type *kemoviewer)
            = (void *) g_object_get_data(G_OBJECT(user_data), "set_exp");
    void *(*get_exp_func)(struct kemoviewer_type *kemoviewer, double *value, int *i_digit)
			= (void *) g_object_get_data(G_OBJECT(user_data), "get_exp");
    
    double current_value;
    int    current_digit;
    double updated = gtk_spin_button_get_value(GTK_SPIN_BUTTON(entry));
    get_exp_func(kemo_gl->kemoview_data, &current_value, &current_digit);
    set_exp_func(updated, current_digit, kemo_gl->kemoview_data);
    
    if(kemoview_debug_flag(kemo_gl)){
        printf("Old value %f\n", (current_value*pow(10,current_digit)));
        printf("New value %f\n",       (updated*pow(10,current_digit)));
    };
    
    draw_double_gl(kemo_gl);
}

static void change_exp_digit_CB(GtkWidget *entry, gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
    void *(*set_exp_func)(double value, int i_digit, struct kemoviewer_type *kemoviewer)
            = (void *) g_object_get_data(G_OBJECT(user_data), "set_exp");
    void *(*get_exp_func)(struct kemoviewer_type *kemoviewer, double *value, int *i_digit)
			= (void *) g_object_get_data(G_OBJECT(user_data), "get_exp");
    
    double current_value;
    int    current_digit;
    int    new_digit = gtk_spin_button_get_value_as_int(GTK_SPIN_BUTTON(entry));
    get_exp_func(kemo_gl->kemoview_data, &current_value, &current_digit);
    set_exp_func(current_value, new_digit, kemo_gl->kemoview_data);
    
    if(kemoview_debug_flag(kemo_gl)){
        printf("Old value %f\n", (current_value*pow(10,current_digit)));
        printf("New value %f\n", (current_value*pow(10,new_digit)));
    };
    
    draw_triple_gl(kemo_gl);
}


struct exp_spin_views * init_exp_spin_views(struct kemoviewer_gl_type *kemo_gl,
                                            int iflag_allow_negative,
                                            void *(*set_exp_func)(double  value, int  i_digit,
                                                                  struct kemoviewer_type *kemoviewer),
                                            void *(*get_exp_func)(struct kemoviewer_type *kemoviewer,
                                                                  double *value, int *i_digit)){
    struct exp_spin_views *exp_spin_vws = alloc_exp_spin_views();
    
    double min_value = 0.0;
    if(iflag_allow_negative){min_value = -10.0;};
    
    exp_spin_vws->spin_exp_buf = gtk_entry_buffer_new("", -1);
	g_object_set_data(G_OBJECT(exp_spin_vws->spin_exp_buf), "kemoview_gl", (gpointer) kemo_gl);
	g_object_set_data(G_OBJECT(exp_spin_vws->spin_exp_buf), "set_exp", (gpointer) set_exp_func);
	g_object_set_data(G_OBJECT(exp_spin_vws->spin_exp_buf), "get_exp", (gpointer) get_exp_func);
    
    exp_spin_vws->adjust_value =  gtk_adjustment_new(1.0, min_value, 10.0, 0.5, 1, 1);
    exp_spin_vws->adjust_digit =  gtk_adjustment_new(0, -30, 30, 1, 1, 1);
    
    exp_spin_vws->spin_exp_value = gtk_spin_button_new(exp_spin_vws->adjust_value, 1.5, 2);
    g_signal_connect(G_OBJECT(exp_spin_vws->spin_exp_value), "value-changed",
                     G_CALLBACK(change_exp_value_CB), G_OBJECT(exp_spin_vws->spin_exp_buf));
    
    exp_spin_vws->spin_exp_digit = gtk_spin_button_new(exp_spin_vws->adjust_digit, 1.5, 0);
    g_signal_connect(G_OBJECT(exp_spin_vws->spin_exp_digit), "value-changed",
                     G_CALLBACK(change_exp_digit_CB), G_OBJECT(exp_spin_vws->spin_exp_buf));
    
    exp_spin_vws->string_power10 = gtk_label_new("x 10^");
    return exp_spin_vws;
};

void set_exp_spin_views(struct kemoviewer_gl_type *kemo_gl,
                        void *(*get_exp_func)(struct kemoviewer_type *kemoviewer,
                                                  double *value, int *i_digit),
                        struct exp_spin_views *exp_spin_vws){
    double current_value;
    int    current_digit;
    get_exp_func(kemo_gl->kemoview_data, &current_value, &current_digit);
    gtk_adjustment_set_value(exp_spin_vws->adjust_value, current_value);
    gtk_adjustment_set_value(exp_spin_vws->adjust_digit, (double) current_digit);
}

void dealloc_exp_spin_views(struct exp_spin_views *exp_spin_vws){
    g_object_unref(exp_spin_vws->string_power10);
    g_object_unref(exp_spin_vws->spin_exp_buf);
    g_object_unref(exp_spin_vws->adjust_value);
    g_object_unref(exp_spin_vws->adjust_digit);
    g_object_unref(exp_spin_vws->spin_exp_value);
    g_object_unref(exp_spin_vws->spin_exp_digit);
    free(exp_spin_vws);
    return;
};


static struct one_exp_spin_menu * alloc_one_exp_spin_menu(void){
    struct one_exp_spin_menu *one_exp_spin_vws;
    one_exp_spin_vws = (struct one_exp_spin_menu *) malloc(sizeof(struct one_exp_spin_menu));
    if (one_exp_spin_vws == NULL) {
        printf("malloc error for one_exp_spin_menu \n");
        exit(0);
    }
    return one_exp_spin_vws;
};

struct one_exp_spin_menu * init_one_exp_spin_menu(struct kemoviewer_gl_type *kemo_gl,
                                                  const char *title,
                                                  int iflag_allow_negative,
                                                  void *(*set_exp_func)(double  value, int  i_digit,
                                                                        struct kemoviewer_type *kemoviewer),
                                                  void *(*get_exp_func)(struct kemoviewer_type *kemoviewer,
                                                                        double *value, int *i_digit)){
    struct one_exp_spin_menu *one_exp_spin_vws = alloc_one_exp_spin_menu();
    
    one_exp_spin_vws->exp_spin_vws = init_exp_spin_views(kemo_gl, iflag_allow_negative,
                                                         set_exp_func, get_exp_func);
//    set_one_exp_spin_menu(kemo_gl, get_exp_func, one_exp_spin_vws);
    
    one_exp_spin_vws->title_exp_menu = gtk_label_new(title);
    
    one_exp_spin_vws->box_exp_menu = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 5);
    gtk_box_append(GTK_BOX(one_exp_spin_vws->box_exp_menu), one_exp_spin_vws->title_exp_menu);
    gtk_box_append(GTK_BOX(one_exp_spin_vws->box_exp_menu), one_exp_spin_vws->exp_spin_vws->spin_exp_value);
    gtk_box_append(GTK_BOX(one_exp_spin_vws->box_exp_menu), one_exp_spin_vws->exp_spin_vws->string_power10);
    gtk_box_append(GTK_BOX(one_exp_spin_vws->box_exp_menu), one_exp_spin_vws->exp_spin_vws->spin_exp_digit);
    return one_exp_spin_vws;
};

void set_one_exp_spin_menu(struct kemoviewer_gl_type *kemo_gl,
                           void *(*get_exp_func)(struct kemoviewer_type *kemoviewer,
                                                 double *value, int *i_digit),
                           struct one_exp_spin_menu *one_exp_spin_vws){
    set_exp_spin_views(kemo_gl, get_exp_func, one_exp_spin_vws->exp_spin_vws);
    return;
}

void dealloc_one_exp_spin_menu(struct one_exp_spin_menu *one_exp_spin_vws){
    dealloc_exp_spin_views(one_exp_spin_vws->exp_spin_vws);
    g_object_unref(one_exp_spin_vws->title_exp_menu);
    g_object_unref(one_exp_spin_vws->box_exp_menu);
    free(one_exp_spin_vws);
    return;
}
