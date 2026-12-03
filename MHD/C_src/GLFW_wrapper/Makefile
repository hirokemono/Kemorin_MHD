#
#
#

KEMO_C_GLFWDIR = $$(C_SRCDIR)/GLFW_wrapper

CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

GLFW_INCLUDES=    \
  $$(C_INCLUDE)   \
  $$(GLFW_CFLAGS)

SRC_KEMOVIEW_GLFW= \
view_modifier_glfw.c       \
render_on_GLFW.c           \
movie_from_GLFW_by_FFMPEG.c

ifdef FFMPEG_CFLAGS
  GLFW_INCLUDES+=     $$(FFMPEG_CFLAGS)
  SRC_KEMOVIEW_GLFW+= kemoview_FFMPEG_encoder.c
endif

OBJ_KEMOVIEW_GLFW= $(addsuffix .o,$(basename $(SRC_KEMOVIEW_GLFW)) )

OBJS_LIST= OBJS_C


#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'KEMO_C_GLFWDIR = $(KEMO_C_GLFWDIR)'   >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_KEMOVIEW_GLFW)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)

mod_list:
	@echo  '$(OBJS_LIST)+= $$(OBJ_KEMOVIEW_GLFW)' >> $(MAKENAME)
	@echo  OBJ_KEMOVIEW_GLFW=  \\ >> $(MAKENAME)
	@echo  $(OBJ_KEMOVIEW_GLFW)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)


depends:
	@echo 'Construct compile list in C_src/GLFW_wrapper'
	@echo '#' >> $(MAKENAME).depends
	@for sources in $(SRC_KEMOVIEW_GLFW) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS_GL) $(C_INCLUDE) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	$$(CC) -c  $$(OPTFLAGS_GL) $(GLFW_INCLUDES)  $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o $(TARGET) *.mod *~
