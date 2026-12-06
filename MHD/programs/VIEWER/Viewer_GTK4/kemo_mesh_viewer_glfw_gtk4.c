/***********************************************************************
 *  kemo_mesh_viewer_glfw_gtk4.c
 *  Kemoview_Cocoa
 *
 *  Created by Hiroaki Matsui on Oct, 20, 2026
 *  Copyright 2026 Dept. of Earth and Planetary Sciences,
 *  Inst. of Science Tokyo. All rights reserved.
 *
 ***********************************************************************/

#include "kemo_mesh_viewer_glfw_gtk4.h"

#define NPIX_X  960
#define NPIX_Y  800

struct kemoview_glfw_top{
    int iflag_glfw_end;
    int iflag_msg_fade;

    int iflag_fast_prev;
    double fast_draw_start;

    float message_opacity;
    double msg_timer_start;

    GLFWwindow *glfw_window;
};

struct kemoviewer_type      *single_kemoview;
struct kemoviewer_gl_type   *kemoview_gl;
struct kemoview_glfw_top    *kemoview_glfw;
struct kemoviewer_gtk_views *mbot;

struct kemoview_glfw_top * alloc_kemoview_glfw_top(void){
    struct kemoview_glfw_top *kemo_glfw;
    kemo_glfw = (struct kemoview_glfw_top *) malloc(sizeof(struct kemoview_glfw_top));
    if (kemo_glfw == NULL) {
        printf("malloc error for kemoview_glfw_top\n");
        exit(0);
    }
    return kemo_glfw;
};

void dealloc_kemoview_glfw_top(struct kemoview_glfw_top *kemo_glfw){
    free(kemo_glfw);
    return;
}


static void mainloop_4_glfw(struct kemoview_glfw_top *kemo_glfw,
                            struct kemoviewer_gtk_views *kemo_gtk4){
    double delta_t;
    int iflag_fast_draw;
//    int icou = 0;
//    int jcou = 0;
/* Loop until the user closes the window */
	while (!glfwWindowShouldClose(kemo_glfw->glfw_window)){
		glfwWindowShouldClose(kemo_glfw->glfw_window);
		
		if(glfwGetWindowAttrib(kemo_glfw->glfw_window,
                               GLFW_FOCUSED) != 0){
            glfwMakeContextCurrent(kemo_glfw->glfw_window);
            glfwPollEvents();
//            icou++;
        }
		
        if(kemo_glfw->iflag_msg_fade == 1){
	        delta_t = glfwGetTime() - kemo_glfw->msg_timer_start;
    	    if(delta_t < 4.5){
                kemo_glfw->message_opacity = log10(10.0 - 2.0*delta_t);
                kemoview_set_message_opacity(kemo_glfw->message_opacity,
                                             single_kemoview);
                draw_full_gl(kemoview_gl);
            }else{
                kemo_glfw->iflag_msg_fade = 0;
            };
        };
        
        if(iflag_fast_draw == 1){
            if(kemo_glfw->iflag_fast_prev == 0){
                kemo_glfw->fast_draw_start = glfwGetTime();
                kemo_glfw->iflag_fast_prev = 1;
            };

            delta_t = glfwGetTime() - kemo_glfw->fast_draw_start;
            if(delta_t > 1.5){
                draw_full_gl(kemoview_gl);
                kemo_glfw->iflag_fast_prev = 0;
            	iflag_fast_draw = 0;
            };
        };

        /* Collect GTK events */
        if(kemo_glfw->iflag_glfw_end == 1) return;
        set_viewmatrix_value(single_kemoview,
                             kemo_gtk4->menu_vws->view_menu,
                             kemo_gtk4->gtk_window);

		if(glfwGetWindowAttrib(kemo_glfw->glfw_window, GLFW_FOCUSED) == 0){
            glfwMakeContextCurrent(NULL);
            
//            gtk_window_set_focus(kemo_gtk4->gtk_window);
//            gtk_window_set_modal(kemo_gtk4->gtk_window, TRUE);
//            gtk_window_present(kemo_gtk4->gtk_window);
            while (g_main_context_pending(NULL)) g_main_context_iteration(NULL, TRUE);
//            jcou++;
        };
//        if(icou%1000==0 || jcou%1000==0) printf("GLFW count: %d, GTK count: %d\n", icou, jcou);
	};
	return;
}

/* Callback functions for GTK */

static void gtkWindowclose_CB(GtkWidget *widget, gpointer user_data){
    GLFWwindow *glfw_win = (GLFWwindow *) user_data;

    gtk_window_destroy(GTK_WINDOW(mbot->gtk_window));
	glfwSetWindowShouldClose(glfw_win, GLFW_TRUE);
}

static void gtkWindowfocus_CB(GtkWidget *widget, gpointer user_data){
    GLFWwindow *glfw_win = (GLFWwindow *) user_data;

    if (gtk_window_is_active(GTK_WINDOW(mbot->gtk_window))) {
        glfwMakeContextCurrent(NULL);
        g_print("GTK window gets active focus.\n");
    } else {
        glfwMakeContextCurrent(glfw_win);
        g_print("GTK window lost active focus.\n");
    }
    return;
}

/* Callbacks for GLFW */ 

void glfwWindowclose_CB(GLFWwindow *window) {
	gtk_window_destroy(GTK_WINDOW(mbot->gtk_window));
	glfwSetWindowShouldClose(window, GLFW_TRUE);
    kemoview_glfw->iflag_glfw_end = 1;
	return;
}

static void glfwWindowFocus_CB(GLFWwindow *glfw_win, int focused) {
    if(focused){
        glfwMakeContextCurrent(glfw_win);
        if(kemoview_debug_flag(kemoview_gl)) printf("GLFW window focused\n");
    } else {
        glfwMakeContextCurrent(NULL);
        if(kemoview_debug_flag(kemoview_gl)) printf("GLFW window lost focuse\n");
    }
    return;
}

void dropFileToGlfw_CB(GLFWwindow *window, int num, const char **paths) {
    struct kv_string *filename;
    
    if(kemoview_debug_flag(kemoview_gl)){
        printf("mbot->submenu_vws in dropFileToGlfw_CB          %p\n", mbot->submenu_vws);
        printf("mbot->menu_vws->evo_gmenu in dropFileToGlfw_CB  %p\n", mbot->menu_vws->evo_gmenu);
    };
    for (int i = 0; i < num; i++){
        filename = kemoview_init_kvstring_by_string(paths[i]);
        int iflag_datatype = open_kemoviewer_file_glfw(kemoview_gl,
                                                       filename,
                                                       mbot->gtk_window);
        open_window_for_opened_file(iflag_datatype,
                                    kemoview_gl,
                                    mbot->submenu_vws,
                                    mbot->menu_vws->evo_gmenu,
                                    mbot->gtk_window);
        printf("Drugged file: %s\n", filename->string);
        kemoview_free_kvstring(filename);
    }
}

void windowSizeCB(GLFWwindow *glfw_win, int width, int height) {
    int nx_buf, ny_buf;
	glfwGetFramebufferSize(glfw_win, &nx_buf, &ny_buf);
	
    kemoview_glfw->message_opacity = 1.0;
	kemoview_update_projection_by_viewer_size(nx_buf, ny_buf,
                                              width, height,
                                              single_kemoview);
	kemoview_set_message_opacity(kemoview_glfw->message_opacity,
                                 single_kemoview);
	glViewport(IZERO, IZERO, (GLint) nx_buf, (GLint) ny_buf);
    kemoview_glfw->iflag_msg_fade = 1;
    kemoview_glfw->msg_timer_start = glfwGetTime();
	
    update_windowsize_menu(kemoview_gl,
                           mbot->menu_vws->view_menu,
                           mbot->gtk_window);
    
    if(kemoview_debug_flag(kemoview_gl)){
        printf("mbot->menu_vws->view_menu in windowSizeCB  %p\n",
               mbot->menu_vws->view_menu);
        printf("retinemode %d\n", kemoview_get_retinamode(single_kemoview));
    };
}

void frameBufferSizeCB(GLFWwindow *window, int nx_buf, int ny_buf){
	int npix_x, npix_y;
	glfwGetWindowSize(window, &npix_x, &npix_y);
/*	printf("frameBufferSizeCB %d %d\n", nx_buf, ny_buf); */
	
    kemoview_glfw->message_opacity = 1.0;
	kemoview_update_projection_by_viewer_size(nx_buf, ny_buf,
                                              npix_x, npix_y,
                                              single_kemoview);
    kemoview_set_message_opacity(kemoview_glfw->message_opacity,
                                 single_kemoview);
	glViewport(IZERO, IZERO, (GLint) nx_buf, (GLint) ny_buf);
    kemoview_glfw->iflag_msg_fade = 1;
    kemoview_glfw->msg_timer_start = glfwGetTime();
	
    if(kemoview_debug_flag(kemoview_gl)){
        printf("mbot->menu_vws->view_menu in frameBufferSizeCB  %p\n", mbot->menu_vws->view_menu);
    };
	update_windowsize_menu(kemoview_gl,
                           mbot->menu_vws->view_menu,
                           mbot->gtk_window);
}

static int find_debug_option(GApplicationCommandLine *cmdline){
    int iflag_debug = 0;
    gint argc = 0;
    gchar **argv = g_application_command_line_get_arguments (cmdline, &argc);
    
  /* Send output back to the calling process */
    g_application_command_line_print(cmdline, "Received %d arguments:\n", argc);
    /*
    for (gint i = 0; i < argc; i++){
        printf("  [%d]: %d: %s\n", i, strlen(argv[i]), argv[i]);
    }
    */
    if(argc > 1){
        iflag_debug = kemoview_compare_strings(argv[1], "-d")
                    + kemoview_compare_strings(argv[1], "-debug");
    }
    g_strfreev(argv);
    return iflag_debug;
}

/* Main GTK window */
static void kemoview_activate(GApplication *app,
                              GApplicationCommandLine *cmdline,
                              gpointer user_data){
    struct kemoview_glfw_top *kemo_glfw = (struct kemoview_glfw_top *) user_data;
    
    int iflag_debug = find_debug_option(cmdline);
    kemoview_set_debug_flag(iflag_debug, kemoview_gl);
    printf("iflag_debug %d\n", kemoview_debug_flag(kemoview_gl));
    
    mbot = alloc_kemoviewer_gtk_views(single_kemoview);
    
    mbot->gtk_window = gtk_application_window_new(GTK_APPLICATION(app));
    gtk_window_set_title(GTK_WINDOW(mbot->gtk_window), "CalypsoView");
    g_signal_connect(G_OBJECT(mbot->gtk_window), "destroy",
                     G_CALLBACK(gtkWindowclose_CB),
                     (gpointer) kemo_glfw->glfw_window);
    g_signal_connect(G_OBJECT(mbot->gtk_window), "notify::is-active",
                     G_CALLBACK(gtkWindowfocus_CB),
                     (gpointer) kemo_glfw->glfw_window);
    
    kemo_glfw->iflag_fast_prev = 0;
    mbot->quitButton = gtk_button_new_with_label("Quit");
    g_signal_connect(G_OBJECT(mbot->quitButton), "clicked",
                     G_CALLBACK(gtkWindowclose_CB), NULL);
    
    make_gtk4_main_menu(kemoview_gl, mbot);
    
    gtk_window_set_child(GTK_WINDOW(mbot->gtk_window), mbot->box_toplevel);
    gtk_widget_set_visible(mbot->gtk_window, TRUE);
    
    mainloop_4_glfw(kemo_glfw, mbot);
}

/* Main routine for C */

int draw_mesh_kemo(int argc, char *argv[]) {
	GtkApplication *app;
    
	int iflag_retinamode = 1;
	/*! glfw Initialization*/
	if(!glfwInit()) return -1;

	glfwWindowHint(GLFW_CONTEXT_VERSION_MAJOR, 3);
	glfwWindowHint(GLFW_CONTEXT_VERSION_MINOR, 3);
	glfwWindowHint(GLFW_OPENGL_PROFILE, GLFW_OPENGL_CORE_PROFILE);

#ifdef __APPLE__
	glfwWindowHint(GLFW_OPENGL_FORWARD_COMPAT, GL_TRUE); // for MacOS
	if(iflag_retinamode == 1){
		glfwWindowHint(GLFW_COCOA_RETINA_FRAMEBUFFER, GLFW_TRUE);
	} else{
		glfwWindowHint(GLFW_COCOA_RETINA_FRAMEBUFFER, GLFW_FALSE);
	};
#endif
	
	glfwWindowHint(GLFW_RED_BITS, 8);
	glfwWindowHint(GLFW_GREEN_BITS, 8);
	glfwWindowHint(GLFW_BLUE_BITS, 8);
	glfwWindowHint(GLFW_ALPHA_BITS, 8);
	glfwWindowHint(GLFW_DEPTH_BITS, 24);
	glfwWindowHint(GLFW_STENCIL_BITS, 8);
    glfwWindowHint(GLFW_SAMPLES, 4);
	glfwWindowHint(GLFW_RESIZABLE, GLFW_TRUE);
	glfwWindowHint(GLFW_DOUBLEBUFFER, GLFW_TRUE);
    glfwWindowHint(GLFW_STEREO, GLFW_FALSE);
	    
/* Create a windowed mode window and its OpenGL context */
    int nx_buf, ny_buf;
    kemoview_glfw = alloc_kemoview_glfw_top();
    kemoview_glfw->glfw_window = open_kemoviwer_glfw_window(NPIX_X, NPIX_Y);
    glfwGetFramebufferSize(kemoview_glfw->glfw_window, &nx_buf, &ny_buf);
    fprintf(
            stdout,
            "INFO: OpenGL Version: %s\n",
            glGetString(GL_VERSION)
            );
    

/* Initialize arrays for viewer */
        
    single_kemoview = kemoview_allocate_single_viwewer_struct();
    kemoview_gl = kemoview_allocate_gl_pointers(single_kemoview);
    kemoview_init_lighting(single_kemoview);
    
    kemoview_set_windowsize(nx_buf, ny_buf, NPIX_X, NPIX_Y,
                            single_kemoview);
	
/* set callback for GLfw*/
	kemoviewer_reset_to_init_angle(single_kemoview);
	glfw_callbacks_init(single_kemoview, kemoview_gl);
	
	/* Set Cllback for drug and Drop into window */
	glfwSetDropCallback(kemoview_glfw->glfw_window, dropFileToGlfw_CB);
	
	/* Set callback for window size changing */
	glfwSetWindowSizeCallback(kemoview_glfw->glfw_window, windowSizeCB);
	/* Set callback for window framebuffer size changing
	glfwSetFramebufferSizeCallback(kemoview_glfw->glfw_window,
                                   frameBufferSizeCB);
	*/
	/* set callback for window focus */
	glfwSetWindowFocusCallback(kemoview_glfw->glfw_window,
                               glfwWindowFocus_CB);
	/* set callback for window focus */
	glfwSetWindowCloseCallback(kemoview_glfw->glfw_window,
                               glfwWindowclose_CB);
	
	/* ! set the perspective and lighting */
    kemoview_init_background_color(single_kemoview);
    kemoview_gl_background_color(single_kemoview);
	kemoview_init_phong_light_list(single_kemoview);
	
	glClear(GL_COLOR_BUFFER_BIT);
    draw_full_gl(kemoview_gl);
    glfwPollEvents();
	glfwPostEmptyEvent();
	
    /*! GTK Initialization*/
    /* gtk_set_locale(); */
    app = gtk_application_new("com.example.GTK4CalypsoView", 
                              G_APPLICATION_HANDLES_COMMAND_LINE);
	g_signal_connect(G_OBJECT(app), "command-line",
                     G_CALLBACK(kemoview_activate),
                     (gpointer) kemoview_glfw);
    g_application_run(G_APPLICATION(app), argc, argv);
	glfwTerminate();
    
    g_object_unref(app);
    return 0;
};
