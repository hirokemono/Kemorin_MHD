#
#
#

VIEWER_GTK3_DIR =    $$(KEMOVIEWER_DIR)/Viewer_GTK3

TARGET_KEMOVIEW_GLFW = CalypsoView_GTK3

CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))
SRC_C = $(shell ls *.c)

MOD_KEMOVIEW_GLFW_GTK3 = \
kemoviewer_glfw_gtk.o \
kemo_mesh_viewer_glfw_gtk.o

LIBS_VIEWER_GTK3 =  \
'$$(LIB_KEMO_GTK3)' \
'$$(LIB_KEMO_C)'

LIB_FILES_VIEWER_GTK3 = \
'$$(LIB_KEMO_GTK3_FILE)' \
'$$(LIB_KEMO_C_FILE)'

GLUT_LIBS= \
  $$(GTK3_LIBS) \
  $$(GLFW_LIBS) \
  $$(OPENGL_LIBS)

GLUT_INCLUDES= \
  $$(C_INCLUDE)   \
  $$(GTK3_CFLAGS) \
  $$(GLFW_CFLAGS)

#ifdef FFMPEG_CFLAGS
  GLUT_INCLUDES+=  $$(FFMPEG_CFLAGS)
  GLUT_LIBS+=      $$(FFMPEG_LIBS)
#endif

#
#  -------------------------------------------------------------------------
#

dir_list:
	@echo 'VIEWER_GTK3_DIR = $(VIEWER_GTK3_DIR)' >> $(MAKENAME)
	@echo 'KEMO_GTKDIR =  $$(C_SRCDIR)/GTK'  >> $(MAKENAME)

target_list:
	@echo 'TARGET_KEMOVIEW_GLFW = $$(BUILDDIR)/$(TARGET_KEMOVIEW_GLFW)' >> $(MAKENAME)
	@echo >> $(MAKENAME)

target_task:
	@echo viewer_gtk3: '$$(TARGET_KEMOVIEW_GLFW)'  >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_KEMOVIEW_GLFW)': \
	'$$(MOD_KEMOVIEW_GLFW_GTK3)'   \
	'$$(LIB_FILES_VIEWER_GTK3)'  \
	>> $(MAKENAME)
	@echo '	$$(CC) $$(OPTFLAGS_GL) $(GLUT_INCLUDES) -o $$(TARGET_KEMOVIEW_GLFW)' \
	'$$(MOD_KEMOVIEW_GLFW_GTK3) -L. $$(LIBS_VIEWER_GTK3) $(GLUT_LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)

lib_name:
	@echo  LIBS_VIEWER_GTK3 =  \\      >> $(MAKENAME)
	@echo  $(LIBS_VIEWER_GTK3)         >> $(MAKENAME)
	@echo  LIB_FILES_VIEWER_GTK3 =  \\ >> $(MAKENAME)
	@echo  $(LIB_FILES_VIEWER_GTK3)    >> $(MAKENAME)
	@echo  '#' >> $(MAKENAME)

mod_list:
	@echo  MOD_KEMOVIEW_GLFW_GTK3 =  \\ >> $(MAKENAME)
	@echo  $(MOD_KEMOVIEW_GLFW_GTK3) >> $(MAKENAME)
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
