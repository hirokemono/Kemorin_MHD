#
#
#

FFTW_C_DIR =     $$(C_SRCDIR)/FFTW_wrapper

CURRENTDIR=$(dir $(realpath $(firstword $(MAKEFILE_LIST))))

SOURCES = $(shell ls *.c)
INCLUDES = $(addsuffix .h,$(basename $(SOURCES)) )

OBJ_FFTW_C = $(addsuffix .o,$(basename $(SOURCES)) )


#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'FFTW_C_DIR =  $(FFTW_C_DIR)'      >> $(MAKENAME)

lib_name:

libtarget:

lib_archve: libtarget
	@echo '	''$$(AR)' '$$(ARFLUGS)' rcsv '$$@' '$$(OBJ_FFTW_C)' >> $(MAKENAME)
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)


mod_list:
	@echo  OBJ_FFTW_C=  \\ >> $(MAKENAME)
	@echo  $(OBJ_FFTW_C)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)

depends:
	@echo 'Construct compile list in C_src/FFTW_wrapper'
	@echo '#' >> $(MAKENAME).depends
	@for sources in $(SOURCES) ; do \
		( \
		cd $(MAKEDIR); \
		$(CC) $(DEPFLAGS) $(OPTFLAGS) $(C_INCLUDE) $(CURRENTDIR)/$$sources >> $(MAKENAME).depends; \
		echo '	''$$(CC)' -c '$$(OPTFLAGS) $$(C_INCLUDE) $$<' >> $(MAKENAME).depends \
		) \
	done

clean:
	rm -f *.o $(TARGET) *.mod *~
