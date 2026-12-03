#
#
#

KEMO_C_GLUTDIR = $$(GTK3_SRCDIR)/Viewer
CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

SOURCES = $(shell ls *.c)
INCLUDE = $(addsuffix .h,$(basename $(SOURCES)) )
OBJ_GTK4_VIEWER = $(addsuffix .o,$(basename $(SOURCES)) )

VIEWER_INCLUDES=   \
  $$(C_INCLUDE)    \
  $$(GTK4_CFLAGS)  \
  $$(GLFW_CFLAGS)


OBJS_LIST= OBJS_GTK3


#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'KEMO_C_GLUTDIR = $$(KEMO_C_GLUTDIR)'   >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_GTK4_VIEWER)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)

mod_list:
	@echo  '$(OBJS_LIST)+= $$(OBJ_GTK4_VIEWER)' >> $(MAKENAME)
	@echo  OBJ_GTK4_VIEWER=  \\ >> $(MAKENAME)
	@echo  $(OBJ_GTK4_VIEWER)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)


depends:
	@echo 'Construct compile list in C_src/GTK3/Viewer'
	@echo '#' >> $(MAKENAME).depends
	@for sources in $(SOURCES) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS_GL) $(C_INCLUDE) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	$$(CC) -c  $$(OPTFLAGS_GL) $(VIEWER_INCLUDES)  $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o $(TARGET) *.mod *~
