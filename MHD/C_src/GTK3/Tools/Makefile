#
#
#

KEMO_GTK3_TOOLS_DIR = $$(C_GTK3_SRCDIR)/Tools
CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

SRC_GTK_C = $(shell ls *.c)
INC_GTK_C = $(addsuffix .h,$(basename $(SRC_GTK_C)) )
OBJ_GTK_C = $(addsuffix .o,$(basename $(SRC_GTK_C)) )

OBJS_LIST= OBJS_GTK3

#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'KEMO_GTK3_TOOLS_DIR =  $(KEMO_GTK3_TOOLS_DIR)'      >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_GTK_C)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)


mod_list:
	@echo  '$(OBJS_LIST)+= $$(OBJ_GTK_C)'  >> $(MAKENAME)
	@echo  OBJ_GTK_C=  \\ >> $(MAKENAME)
	@echo  $(OBJ_GTK_C)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)


depends:
	@echo 'Construct compile list in C_src/GTK3/Tools'
	@echo '#' > $(MAKENAME).tmp
	@for sources in $(SRC_GTK_C) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS_GL) $(C_INCLUDE) $(GTK3_CFLAGS) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	''$$(CC)' -c '$$(OPTFLAGS_GL) $$(C_INCLUDE) $$(GTK3_CFLAGS) $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o $(TARGET) *.mod *~
