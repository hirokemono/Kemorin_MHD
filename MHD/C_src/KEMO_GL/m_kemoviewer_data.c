/*
//  m_kemoviewer_data.c
//  Kemoview_Cocoa
//
//  Created by Hiroaki Matsui on 12/08/13.
//
*/

#include "m_kemoviewer_data.h"

int set_image_format_id_by_ext(const char *file_ext){
};

int set_movie_format_id_by_ext(const char *file_ext){
};

void set_default_image_format_id(struct kemoviewer_type *kemo_sgl, int input){
    kemo_sgl->id_def_image_format = input;
    return;
}
void set_default_movie_format_id(struct kemoviewer_type *kemo_sgl, int input){
    kemo_sgl->id_def_movie_format = input;
    return;
}

int send_default_image_format_id(struct kemoviewer_type *kemo_sgl){return kemo_sgl->id_def_image_format;};
int send_default_movie_format_id(struct kemoviewer_type *kemo_sgl){return kemo_sgl->id_def_movie_format;};
