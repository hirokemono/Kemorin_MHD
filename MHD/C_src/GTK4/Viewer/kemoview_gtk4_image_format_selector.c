/***********************************************************************
 *  kemoview_gtk4_image_format_selector.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemoview_gtk4_image_format_selector.h"

const char * const hd_NoImage =   "No Image";  //  NO_SAVE_FILE
const char * const hd_PNGimage =  "PNG";       //  SAVE_PNG
const char * const hd_BMPimage =  "BMP";       //  SAVE_BMP
const char * const hd_Movie =     "Movie";     //  SAVE_QT_MOVIE

const char * const image_fmt_list[] = {hd_NoImage,
                                       hd_PNGimage,
                                       hd_BMPimage,
                                       NULL};

const char * const movie_fmt_list[] = {hd_NoImage,
                                       hd_PNGimage,
                                       hd_BMPimage,
#ifdef FFMPEG
                                       hd_Movie,
#endif
                                       NULL};


/*    Buttons to set rotation movie image format  */
static void init_image_format_dropdown(int id_image_format,
                                       GtkWidget *file_format_button){
    if(id_image_format == SAVE_BMP){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(file_format_button), 2);
    }else if(id_image_format == SAVE_PNG){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(file_format_button), 1);
    }else{
        gtk_drop_down_set_selected(GTK_DROP_DOWN(file_format_button), 0);
    };
    return;
}

static void init_movie_format_dropdown(int id_image_format,
                                       GtkWidget *file_format_button){
    if(id_image_format == SAVE_QT_MOVIE){
        gtk_drop_down_set_selected(GTK_DROP_DOWN(file_format_button), 3);
    }else{
        init_image_format_dropdown(id_image_format, file_format_button);
    };
    return;
}

static int find_selected_movie_format(const char *text){
    int index_mode = -100;
    if(kemoview_compare_string((int) strlen(text), text, hd_Movie) > 0){index_mode = SAVE_QT_MOVIE;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_PNGimage) > 0){index_mode = SAVE_PNG;}
    else if(kemoview_compare_string((int) strlen(text), text, hd_BMPimage) > 0){index_mode = SAVE_BMP;}
    else {index_mode = NO_SAVE_FILE;};
    
    printf("Selected format %d %s\n", index_mode, text);
    return index_mode;
}

static void selected_movie_format_CB(GtkDropDown *dropdown,
                                     GParamSpec *pspec,
                                     gpointer user_data){
    struct kemoviewer_gl_type *kemo_gl
            = (struct kemoviewer_gl_type *) g_object_get_data(G_OBJECT(user_data), "kemoview_gl");
/* The dropdown model returns a GtkStringObject when created from strings */
    GtkStringObject *selected_item = GTK_STRING_OBJECT(gtk_drop_down_get_selected_item(dropdown));
    
    if(selected_item == NULL) return;
    const char *text = gtk_string_object_get_string(selected_item);
    int id_image_format = find_selected_movie_format(text);
    kemoview_set_view_integer(IMAGE_FORMAT_FLAG, id_image_format,
                              kemo_gl->kemoview_data);
    return;
}


static GtkWidget * init_image_format_button(struct kemoviewer_gl_type *kemo_gl,
                                            GtkStringList *image_format_model){
    GtkWidget *image_format_button;
    
    GtkEntryBuffer *entry_buf = gtk_entry_buffer_new("", -1);
    g_object_set_data(G_OBJECT(entry_buf), "kemoview_gl", (gpointer) kemo_gl);
    
    image_format_button = init_list_button_by_list_model(image_format_model);
    g_signal_connect(G_OBJECT(image_format_button), "notify::selected-item", 
                     G_CALLBACK (selected_movie_format_CB), G_OBJECT(entry_buf));
    
    return image_format_button;
}



static struct image_format_menu * alloc_image_format_menu(void){
    struct image_format_menu *image_format_vws
            = (struct image_format_menu *) malloc(sizeof(struct image_format_menu));
    if (image_format_vws == NULL) {
        printf("malloc error for image_format_menu\n");
        exit(0);
    }
    return image_format_vws;
};

struct image_format_menu * init_image_format_frame(struct kemoviewer_gl_type *kemo_gl){
    struct image_format_menu *image_format_vws = alloc_image_format_menu();
    
    GtkStringList *image_format_model = gtk_string_list_new(image_fmt_list);
    image_format_vws->image_format_button = init_image_format_button(kemo_gl,
                                                                     image_format_model);
    g_object_unref(image_format_model);
    
    GtkStringList *movie_format_model = gtk_string_list_new(movie_fmt_list);
    image_format_vws->movie_format_button = init_image_format_button(kemo_gl,
                                                                     movie_format_model);
    g_object_unref(movie_format_model);
    
    GtkWidget *grid_image_format = gtk_grid_new();
    gtk_grid_attach(GTK_GRID(grid_image_format), gtk_label_new("Image Format: "),       0, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_image_format), image_format_vws->image_format_button, 1, 0, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_image_format), gtk_label_new("Movie Format: "),       0, 1, 1, 1);
    gtk_grid_attach(GTK_GRID(grid_image_format), image_format_vws->movie_format_button, 1, 1, 1, 1);
    
    image_format_vws->frame_image_format = wrap_into_frame_gtk4("Output format", grid_image_format);
    return image_format_vws;
}

void set_image_format_menu(struct kemoviewer_gl_type *kemo_gl,
                           struct image_format_menu *image_format_vws){
    int id_format = kemoview_get_view_integer(kemo_gl->kemoview_data, IMAGE_FORMAT_FLAG);
    init_image_format_dropdown(id_format, image_format_vws->image_format_button);
    id_format =     kemoview_get_view_integer(kemo_gl->kemoview_data, MOVIE_FORMAT_FLAG);
    init_movie_format_dropdown(id_format, image_format_vws->movie_format_button);
    return;
};

void dealloc_image_format_menu(struct image_format_menu *image_format_vws){
    g_object_unref(image_format_vws->frame_image_format);
    g_object_unref(image_format_vws->image_format_button);
    g_object_unref(image_format_vws->movie_format_button);
    free(image_format_vws);
    return;
};
