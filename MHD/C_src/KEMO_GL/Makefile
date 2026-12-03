#
#
#

KEMO_C_GLDIR =   $$(C_SRCDIR)/KEMO_GL
CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

SRC_C_GL = $(shell ls *.c)
INC_C_GL = $(addsuffix .h,$(basename $(SRC_C_GL)) )
OBJ_C_GL = $(addsuffix .o,$(basename $(SRC_C_GL)) )

OBJS_LIST= OBJS_C

#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'KEMO_C_GLDIR =   $(KEMO_C_GLDIR)'     >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_C_GL)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)


mod_list:
	@echo  '$(OBJS_LIST)+= $$(OBJ_C_GL)'  >> $(MAKENAME)
	@echo  OBJ_C_GL=  \\ >> $(MAKENAME)
	@echo  $(OBJ_C_GL) >> $(MAKENAME)
	@echo   >> $(MAKENAME)


depends:
	@echo 'Construct compile list in C_src/KEMO_GL'
	@echo '#' >> $(MAKENAME).depends
	@for sources in $(SRC_C_GL) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS_GL) $(C_INCLUDE) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	''$$(CC)' -c '$$(OPTFLAGS_GL) $$(C_INCLUDE) $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o $(TARGET) *.mod *~
