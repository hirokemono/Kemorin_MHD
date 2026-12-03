#
#
#

C_SRCDIR = $$(MHDDIR)/C_src

LIB_KEMO_C =       -lcalypso_viz
LIB_KEMO_C_FILE = libcalypso_viz.a

OBJS_C=

SUBDIRS =     \
 CORE_C       \
 CONTROLS     \
 KEMO_GL      \
 GLSL         \
 GLFW_wrapper

ifdef ZLIB_LIBS
  SUBDIRS+= ZLIB_wrapper
endif

ifdef PNG_LIBS
  SUBDIRS+= PNG_wrapper
endif

ifdef GTK3_CFLAGS
  SUBDIRS+= GTK3
endif

ifdef GTK4_CFLAGS
  SUBDIRS+= GTK4
endif

#
#  -------------------------------------------------------------------------
#

dir_list:
	@echo 'C_SRCDIR =     $(C_SRCDIR)'      >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@for dir in $(SUBDIRS) ; do \
		( \
		echo 'generate diectory list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKEDIR='$(MAKEDIR)'     \
		MAKENAME='$(MAKENAME)'   \
		F90_LOCAL='$(F90_LOCAL)'   \
		dir_list; \
		 ) \
	done
	@echo '#' >> $(MAKENAME)

lib_name:
	@echo 'LIB_KEMO_C =      $(LIB_KEMO_C)'       >> $(MAKENAME)
	@echo 'LIB_KEMO_C_FILE = $(LIB_KEMO_C_FILE)'  >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@for dir in  $(SUBDIRS) ; do \
		( \
		echo 'generate library list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKEDIR='$(MAKEDIR)' \
		MAKENAME='$(MAKENAME)' \
		OPENGL_LIBS='$(OPENGL_LIBS)'  \
		lib_name; \
		 ) \
	done
	@echo '#' >> $(MAKENAME)

lib_tasks: libtarget lib_archve
	@echo '	''$$(RANLIB) $$@' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)

libtarget:
	@echo  '$$(LIB_KEMO_C_FILE): $$(OBJS_C)' >> $(MAKENAME)

lib_archve: 
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKENAME='$(MAKENAME)' \
		lib_archve \
		) \
	done


mod_list:
	@echo  'OBJS_C = $(OBJS_C)' >> $(MAKENAME)
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		ZLIB_LIBS='$(ZLIB_LIBS)'         \
		PNG_LIBS='$(PNG_LIBS)'           \
		FFTW3_C='$(FFTW3_C)'             \
		GLFW_CFLAGS='$(GLFW_LIBS)'       \
		FFMPEG_CFLAGS="$(FFMPEG_CFLAGS)" \
		OBJS_LIST='OBJS_C'               \
		MAKENAME='$(MAKENAME)' \
		mod_list \
		) \
	done

depends:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		echo 'Copy compile list for ' $$dir ; \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		F90_LOCAL='$(F90_LOCAL)'   \
		CC='$(CC)'                 \
		MHDDIR='$(MHDDIR)' \
		MAKENAME='$(MAKENAME)' \
		DEPFLAGS='$(DEPFLAGS)' \
		OPTFLAGS_GL='$(OPTFLAGS_GL)' \
		C_INCLUDE='$(C_INCLUDE)' \
		GTK3_CFLAGS='$(GTK3_CFLAGS)' \
		GLFW_CFLAGS='$(GLFW_CFLAGS)' \
		FFMPEG_CFLAGS="$(FFMPEG_CFLAGS)" \
		depends \
		) \
	done

clean:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		clean \
		) \
	done
	
	rm -f *.o *.mod *~ *.par *.diag *.a
