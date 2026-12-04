#
#
#

VIEWER_GTK4_DIR =    $$(VIEWER_GTK4_DIR)/Viewer_GTK4

TARGET_KEMOVIEW_GLFW_GTK4 = CalypsoView_GLFW

CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))
SRC_C = $(shell ls *.c)

MOD_KEMOVIEW_GLFW_GTK4 =     \
kemo_mesh_viewer_glfw_gtk4.o \
main_kemoviewer_glfw_gtk4.o

LIBS_VIEWER_GTK4 =  \
'$$(LIB_KEMO_GTK4)' \
'$$(LIB_KEMO_C)'

LIB_FILES_VIEWER_GTK4 =  \
'$$(LIB_KEMO_GTK4_FILE)' \
'$$(LIB_KEMO_C_FILE)'

GLUT_LIBS= \
  $$(GTK4_LIBS) \
  $$(GLFW_LIBS) \
  $$(OPENGL_LIBS)

GLUT_INCLUDES= \
  $$(C_INCLUDE)   \
  $$(GTK4_CFLAGS) \
  $$(GLFW_CFLAGS)

#ifdef FFMPEG_CFLAGS
  GLUT_INCLUDES+=  $$(FFMPEG_CFLAGS)
  GLUT_LIBS+=      $$(FFMPEG_LIBS)
#endif

#
#  -------------------------------------------------------------------------
#

dir_list:
	@echo 'VIEWER_GTK4_DIR = $(VIEWER_GTK4_DIR)' >> $(MAKENAME)
	@echo 'KEMO_GTKDIR =  $$(C_SRCDIR)/GTK'  >> $(MAKENAME)

target_list:
	@echo 'TARGET_KEMOVIEW_GLFW_GTK4 = $$(BUILDDIR)/$(TARGET_KEMOVIEW_GLFW_GTK4)' >> $(MAKENAME)
	@echo >> $(MAKENAME)

target_task:
	@echo viewer_gtk4: '$$(TARGET_KEMOVIEW_GLFW_GTK4)'  >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_KEMOVIEW_GLFW_GTK4)': \
	'$$(MOD_KEMOVIEW_GLFW_GTK4)'   \
	'$$(LIB_FILES_VIEWER_GTK4)'  \
	>> $(MAKENAME)
	@echo '	$$(CC) $$(OPTFLAGS_GL) $(GLUT_INCLUDES) -o $$(TARGET_KEMOVIEW_GLFW_GTK4)' \
	'$$(MOD_KEMOVIEW_GLFW_GTK4) -L. $$(LIBS_VIEWER_GTK4) $(GLUT_LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)

lib_name:
	@echo  LIBS_VIEWER_GTK4 =  \\      >> $(MAKENAME)
	@echo  $(LIBS_VIEWER_GTK4)         >> $(MAKENAME)
	@echo  LIB_FILES_VIEWER_GTK4 =  \\ >> $(MAKENAME)
	@echo  $(LIB_FILES_VIEWER_GTK4)    >> $(MAKENAME)
	@echo  '#' >> $(MAKENAME)

mod_list:
	@echo  MOD_KEMOVIEW_GLFW_GTK4 =  \\ >> $(MAKENAME)
	@echo  $(MOD_KEMOVIEW_GLFW_GTK4) >> $(MAKENAME)
	@echo  '#' >> $(MAKENAME)

depends:
	@echo '#' >> $(MAKENAME).depends
	@for sources in $(SRC_C) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS) $(C_INCLUDE) -I. $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	$$(CC) -c $$(OPTFLAGS_GL) $(GLUT_INCLUDES) $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o *~ *.mod *.diag *.L
