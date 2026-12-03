#
#
#

KEMO_C_GLUTDIR = $$(C_GTK3_SRCDIR)/Viewer
CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

SRC_GLUT_C = $(shell ls kemoview_gtk*.c tree_view_*.c)
INC_GLUT_C = $(addsuffix .h,$(basename $(SRC_GLUT_C)) )
OBJ_GLUT_C = $(addsuffix .o,$(basename $(SRC_GLUT_C)) )

GLUT_INCLUDES= \
  $$(C_INCLUDE)   \
  $$(GTK3_CFLAGS) \
  $$(GLFW_CFLAGS)

OBJ_KEMOVIEW_GLUT= $(addsuffix .o,$(basename $(SRC_GLUT_C)) )

OBJS_LIST= OBJS_GTK3


#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'KEMO_C_GLUTDIR = $$(KEMO_C_GLUTDIR)'   >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_KEMOVIEW_GLUT)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)

mod_list:
	@echo  '$(OBJS_LIST)+= $$(OBJ_KEMOVIEW_GLUT)' >> $(MAKENAME)
	@echo  OBJ_KEMOVIEW_GLUT=  \\ >> $(MAKENAME)
	@echo  $(OBJ_KEMOVIEW_GLUT)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)


depends:
	@echo 'Construct compile list in C_src/GTK3/Viewer'
	@echo '#' > $(MAKENAME).tmp
	@for sources in $(SRC_GLUT_C) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS_GL) $(C_INCLUDE) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	$$(CC) -c  $$(OPTFLAGS_GL) $(GLUT_INCLUDES)  $$<' >> $(MAKENAME).depends \
		) \
	done
	@rm $(MAKENAME).tmp

clean:
	rm -f *.o $(TARGET) *.mod *~
