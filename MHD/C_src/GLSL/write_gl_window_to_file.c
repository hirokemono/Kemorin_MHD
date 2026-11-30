
/* write_gl_window_to_file.c */

#include "write_gl_window_to_file.h"

#define I_BUFFERSIZE 10000000


int set_image_format_id_by_ext(const char *file_ext){
    int id_format;
    if      (cmp_no_case_c(file_ext, "png")){
        id_format = SAVE_PNG;
    }else if(cmp_no_case_c(file_ext, "bmp")){
        id_format = SAVE_BMP;
    }else if(cmp_no_case_c(file_ext, "pdf")){
        id_format = SAVE_PDF;
    }else{
        id_format = NO_SAVE_FILE;
    };
    return id_format;
};

int set_movie_format_id_by_ext(const char *file_ext){
    int id_format;
    if   (   cmp_no_case_c(file_ext, "moov")
          || cmp_no_case_c(file_ext, "mov")
          || cmp_no_case_c(file_ext, "mp4")){
        id_format = SAVE_QT_MOVIE;
    }else{
        id_format = set_image_format_id_by_ext(file_ext);
    };
    return id_format;
};


/*  Routines using libpng */
#ifdef PNG_OUTPUT
void write_gl_window_to_file(int iflag_img, const char *fhead, int nwin_x, int nwin_y,
                             unsigned char *image){
    unsigned char **image_2d;

    if (iflag_img == SAVE_PNG){
        image_2d = alloc_img_buffer_2_png_rgb(nwin_x, nwin_y);
        flip_gl_bitmap_to_img2d(nwin_x, nwin_y, image, image_2d);
        write_png_rgb(fhead, (png_uint_32) nwin_x,(png_uint_32) nwin_y, image_2d);
        dealloc_img_buffer_2_png(nwin_y, image_2d);
    }else if(iflag_img == SAVE_BMP)  {
		pixout_BMP_c(fhead, nwin_x, nwin_y, image); 
	}else if(iflag_img == SAVE_PPM_B) {
		pixout_ppm_p6_c(fhead, nwin_x, nwin_y, image);
	}else if(iflag_img == SAVE_PPM_A) {
		pixout_ppm_p3_c(fhead, nwin_x, nwin_y, image);
	}
    return;
}

void write_gl_window_step_file(int iflag_img, int istep, const char *fhead,
			int nwin_x, int nwin_y, unsigned char *image){
	char fhead_step[LENGTHBUF];
	
	sprintf(fhead_step, "%s.%d%c",fhead, istep,'\0');
	/* printf("file header: %s \n",fhead_step); */
	write_gl_window_to_file(iflag_img, fhead_step, nwin_x, nwin_y, image);
	return;
}
#endif
