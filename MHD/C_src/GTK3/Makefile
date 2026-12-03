#
#
#

C_GTK3_SRCDIR = $$(C_SRCDIR)/GTK3

LIB_KEMO_GTK3 =     -lkemo_gtk3
LIB_KEMO_GTK3_FILE = libkemo_gtk3.a

OBJS_GTK3=

SUBDIRS =     \
Tools         \
Viewer


#  -------------------------------------------------------------------------
#

dir_list:
	@echo 'C_GTK3_SRCDIR =     $(C_GTK3_SRCDIR)'      >> $(MAKENAME)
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
	@echo  'LIB_KEMO_GTK3 =      $(LIB_KEMO_GTK3)'       >> $(MAKENAME)
	@echo  'LIB_KEMO_GTK3_FILE = $(LIB_KEMO_GTK3_FILE)'  >> $(MAKENAME)
	@echo   >> $(MAKENAME)

lib_tasks: lib_archve
	@echo '#' >> $(MAKENAME)


libtarget:
	@echo '#' >> $(MAKENAME)
	@echo '$$(LIB_KEMO_GTK3_FILE): $$(OBJS_GTK3)' >> $(MAKENAME)

lib_archve: libtarget
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKENAME='$(MAKENAME)' \
		lib_archve \
		) \
	done

mod_list:
	@echo  'OBJS_GTK3 = $(OBJS_GTK3)' >> $(MAKENAME)
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		ZLIB_LIBS='$(ZLIB_LIBS)'         \
		PNG_LIBS='$(PNG_LIBS)'           \
		GLFW_CFLAGS='$(GLFW_LIBS)'       \
		FFMPEG_CFLAGS='$(FFMPEG_CFLAGS)' \
		OBJS_LIST='OBJS_GTK3'            \
		MAKENAME='$(MAKENAME)'           \
		mod_list \
		) \
	done

depends:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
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
		GLFW_CFLAGS="$(GLFW_CFLAGS)" \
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
