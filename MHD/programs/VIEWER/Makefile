#
#
#

KEMOVIEWER_DIR = $$(PROG_DIR)/VIEWER

SUBDIRS =

ifdef GTK3_CFLAGS
  SUBDIRS += Viewer_GTK3
endif
ifdef GTK4_CFLAGS
  SUBDIRS += Viewer_GTK4
endif

#
#  -------------------------------------------------------------------------
#

dir_list:
	@echo 'KEMOVIEWER_DIR = $(KEMOVIEWER_DIR)'     >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@for dir in $(SUBDIRS); do \
		( \
		echo 'generate diectory list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		ROCM_CFLAGS='$(ROCM_CFLAGS)' \
		MAKENAME='$(MAKENAME)' \
		dir_list \
		) \
	done
	@echo '#' >> $(MAKENAME)

target_list:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		BUILDDIR='$(BUILDDIR)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		ROCM_CFLAGS='$(ROCM_CFLAGS)' \
		MAKENAME='$(MAKENAME)' \
		target_list \
		) \
	done

target_task:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKENAME='$(MAKENAME)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		ROCM_CFLAGS='$(ROCM_CFLAGS)' \
		target_task \
		) \
	done


lib_name:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		echo 'generate library list for ' $$dir ; \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKENAME='$(MAKENAME)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		lib_name \
		) \
	done

lib_tasks:

mod_list:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKENAME='$(MAKENAME)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		ROCM_CFLAGS='$(ROCM_CFLAGS)' \
		mod_list \
		) \
	done

depends:
	@for dir in $(SUBDIRS); do \
		( \
		echo 'Construct compile list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		CC='$(CC)'   \
		MAKE_MOD_DEP='$(MAKE_MOD_DEP)' \
		MHDDIR='$(MHDDIR)' \
		MAKEDIR='$(MAKEDIR)' \
		MAKENAME='$(MAKENAME)' \
		DEPFLAGS='$(DEPFLAGS)' \
		OPTFLAGS='$(OPTFLAGS)' \
		C_INCLUDE='$(C_INCLUDE)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		FFMPEG_CFLAGS='$(FFMPEG_CFLAGS)' \
		depends; \
		) \
	done

clean:
	@for dir in $(SUBDIRS); do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		clean \
		) \
	done
	
	rm -f *.o *.mod *~ *.par *.diag *.a
