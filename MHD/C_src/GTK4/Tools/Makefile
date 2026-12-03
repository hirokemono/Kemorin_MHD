#
#
#

KEMO_GTK4_TOOLS_DIR = $$(C_GTK4_SRCDIR)/Tools
CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

SOURCES =       $(shell ls *.c)
INCLUDES =      $(addsuffix .h,$(basename $(SOURCES)) )
OBJ_GTK4_BASE = $(addsuffix .o,$(basename $(SOURCES)) )

OBJS_LIST= OBJS_GTK4

VIEWER_INCLUDES=   \
  $$(C_INCLUDE)    \
  $$(GTK4_CFLAGS)  \
  $$(GLFW_CFLAGS)

#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'KEMO_GTK4_TOOLS_DIR =  $(KEMO_GTK3_TOOLS_DIR)'      >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_GTK4_BASE)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)


mod_list:
	@echo  '$(OBJS_LIST)+= $$(OBJ_GTK4_BASE)'  >> $(MAKENAME)
	@echo  OBJ_GTK4_BASE=  \\ >> $(MAKENAME)
	@echo  $(OBJ_GTK4_BASE)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)


depends:
	@echo 'Construct compile list in C_src/GTK3/Tools'
	@echo '#' >> $(MAKENAME).depends
	@for sources in $(SOURCES) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS_GL) $(C_INCLUDE) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	''$$(CC)' -c '$$(OPTFLAGS_GL) $(VIEWER_INCLUDES) $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o $(TARGET) *.mod *~
