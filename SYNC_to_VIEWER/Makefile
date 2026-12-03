#! /bin/csh
#
#
# -------  do not edit folloing lines
#

SRCDIR=
BUILDDIR= 
MHDDIR =
EXPDIR=         $(SRCDIR)/examples
TESTDIR=        $(SRCDIR)/tests

MAKENAME=       $(MAKEDIR)/Makefile

#
#   zlib and libpng settings
#
ZLIB_CFLAGS =
ZLIB_LIBS =
#
PNG_CFLAGS =
PNG_LIBS = 
#
COCOA_FLAG= -D__APPLE__
OPENGL_INC = 
OPENGL_LIBS= 
#

SUBDIRS =     \
C_src         \
programs


C_INCLUDE = -I.

PROGRAMS=
CPP_FLAGS =
DEPFLAGS= -MM -w -DDEPENDENCY_CHECK

ifdef ZLIB_LIBS
  CPP_FLAGS += -DZLIB_IO
  C_INCLUDE+= $$(ZLIB_CFLAGS)
endif
ifdef PNG_LIBS
  CPP_FLAGS += -DPNG_OUTPUT
  C_INCLUDE+= $$(PNG_CFLAGS) 
endif

ifdef OPENGL_LIBS
  ifdef GLFW_LIBS
    CPP_FLAGS+= -DGLFW3
    C_INCLUDE+= $$(GLFW_CFLAGS)
  endif

  ifdef FFMPEG_LIBS
    CPP_FLAGS+= -DFFMPEG
    C_INCLUDE+= $$(FFMPEG_CFLAGS)
  endif

  ifdef GTK3_LIBS
    PROGRAMS+= viewer_gtk3
  endif
  ifdef GTK4_LIBS
    PROGRAMS+= viewer_gtk4
  endif

  OPENGL_LIBRARIES = $(OPENGL_LIBS) $$(PNG_LIBS) $$(ZLIB_LIBS)
  OPTFLAGS_GL=  $$(OPTFLAGS) $(CPP_FLAGS) $$(OPENGL_INC) $$(PNG_CFLAGS)
endif

#  Add include directory for all C source files
C_INCLUDE+=                    \
-I$(MHDDIR)/C_src              \
\
-I$(MHDDIR)/C_src/FFTW_wrapper \
-I$(MHDDIR)/C_src/ZLIB_wrapper \
-I$(MHDDIR)/C_src/PNG_wrapper  \
-I$(MHDDIR)/C_src/GLFW_wrapper \
-I$(MHDDIR)/C_src/CORE_C       \
-I$(MHDDIR)/C_src/GLSL         \
-I$(MHDDIR)/C_src/CONTROLS     \
-I$(MHDDIR)/C_src/KEMO_GL      \
-I$(MHDDIR)/C_src/GTK3         \
-I$(MHDDIR)/C_src/GTK3/Tools   \
-I$(MHDDIR)/C_src/GTK3/Viewer  \
-I$(MHDDIR)/C_src/GTK4         \
-I$(MHDDIR)/C_src/GTK4/Tools   \
-I$(MHDDIR)/C_src/GTK4/Viewer

#
#  -------------------------------------------------------------------------
#

.SUFFIXES: .o .f90

.f90.o:
	$(F90) -o $@ @<



all: makemake

depends:
	if [ ! -d $(MAKEDIR) ]; then \
		mkdir $(MAKEDIR); \
	fi
	if [ ! -d $(BUILDDIR) ]; then \
		mkdir $(BUILDDIR); \
	fi
	@rm -f $(MAKEDIR)/Makefile.depends
	echo   Gmake: $(GMAKE)
	@for dir in $(SUBDIRS) ; do \
		( \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MHDDIR='$(MHDDIR)' \
		MAKEDIR='$(MAKEDIR)' \
		MAKENAME='$(MAKENAME)' \
		F90_LOCAL='$(F90_LOCAL)'   \
		CC="$(CC)"                 \
		DEPFLAGS='$(DEPFLAGS)' \
		OPTFLAGS_GL='$(OPTFLAGS_GL)' \
		C_INCLUDE='$(C_INCLUDE)' \
		GTK3_CFLAGS="$(GTK3_CFLAGS)" \
		GTK4_CFLAGS="$(GTK4_CFLAGS)" \
		GLFW_CFLAGS="$(GLFW_CFLAGS)" \
		FFMPEG_CFLAGS="$(FFMPEG_CFLAGS)" \
		MAKE_MOD_DEP='$(MAKE_MOD_DEP)' \
		depends; \
		) \
	done


makemake:
	mkdir -p $(MAKEDIR); \
	mkdir -p $(BUILDDIR); \
	
	echo "Create module list"
	$(GMAKE) \
	GMAKE='$(GMAKE)' \
	MHDDIR='$(MHDDIR)' \
	MAKEDIR='$(MAKEDIR)' \
	MAKENAME='$(MAKENAME)' \
	F90_LOCAL='$(F90_LOCAL)'   \
	CC="$(CC)"                 \
	DEPFLAGS='$(DEPFLAGS)' \
	OPTFLAGS_GL='$(OPTFLAGS_GL)' \
	C_INCLUDE='$(C_INCLUDE)' \
	GTK3_CFLAGS='$(GTK3_CFLAGS)' \
	GLFW_CFLAGS="$(GLFW_CFLAGS)" \
	FFMPEG_CFLAGS="$(FFMPEG_CFLAGS)" \
	MAKE_MOD_DEP='$(MAKE_MOD_DEP)' \
	depends;
	
	echo '#' > $(MAKENAME)
	echo '# Makefile for Calypso Dynamo simulation package' >> $(MAKENAME)
	echo '#' >> $(MAKENAME)
	$(GMAKE) makeheaders \
		MAKENAME="$(MAKENAME)"
	
	@echo '#' >> $(MAKENAME)
	@echo 'create directory list...'
	@for dir in $(SUBDIRS) ; do \
		( \
		echo 'generate diectory list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKEDIR='$(MAKEDIR)'         \
		MAKENAME='$(MAKENAME)'       \
		F90_LOCAL='$(F90_LOCAL)'     \
		GTK3_CFLAGS="$(GTK3_CFLAGS)" \
		GTK4_CFLAGS="$(GTK4_CFLAGS)" \
		dir_list; \
		 ) \
	done
	@echo '#' >> $(MAKENAME)
	@echo '# -----------------------------------------------------------' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# target lists ' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'PROGRAMS= $(PROGRAMS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'create excecute file list...'
	@for dir in programs ; do \
		( \
		echo 'generate target list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		BUILDDIR='$(BUILDDIR)' \
		MAKENAME='$(MAKENAME)' \
		GTK3_CFLAGS="$(GTK3_CFLAGS)" \
		GTK4_CFLAGS="$(GTK4_CFLAGS)" \
		target_list; \
		 ) \
	done
	@echo '#' >> $(MAKENAME)
	@echo '# -----------------------------------------------------------' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# library lists' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'create library file name list...'
	@for dir in  $(SUBDIRS) ; do \
		( \
		echo 'generate library list for ' $$dir ; \
		cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKEDIR='$(MAKEDIR)' \
		MAKENAME='$(MAKENAME)' \
		GTK3_CFLAGS="$(GTK3_CFLAGS)" \
		GTK4_CFLAGS="$(GTK4_CFLAGS)" \
		lib_name; \
		 ) \
	done
	@echo '#' >> $(MAKENAME)
	@echo '# -----------------------------------------------------------' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# objects list' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'create object module list...'
	@for dir in $(SUBDIRS) ; do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		ZLIB_LIBS='$(ZLIB_LIBS)'     \
		PNG_LIBS='$(PNG_LIBS)'       \
		GLFW_CFLAGS="$(GLFW_CFLAGS)" \
		FFMPEG_CFLAGS="$(FFMPEG_CFLAGS)" \
		OPENGL_LIBS='$(OPENGL_LIBS)'  \
		GTK3_CFLAGS="$(GTK3_CFLAGS)" \
		GTK4_CFLAGS="$(GTK4_CFLAGS)" \
		MAKEDIR='$(MAKEDIR)' \
		MAKENAME='$(MAKENAME)' \
		mod_list; \
		 ) \
	done
	@echo '' >> $(MAKENAME)
	@echo 'create excecution construct list...'
	@echo '#' >> $(MAKENAME)
	@echo 'all: $$(PROGRAMS)' >> $(MAKENAME)
	@for dir in programs ; do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		MAKENAME='$(MAKENAME)' \
		GTK3_CFLAGS="$(GTK3_CFLAGS)" \
		GTK4_CFLAGS="$(GTK4_CFLAGS)" \
		target_task \
		) \
	done
	@echo 'create library construct list...'
	@echo '#' >> $(MAKENAME)
	@echo '# Rules for libralies' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@for dir in $(SUBDIRS) ; do \
		( cd $${dir};  \
		$(GMAKE) \
		GMAKE='$(GMAKE)' \
		OPENGL_LIBS='$(OPENGL_LIBS)' \
		GTK3_LIBS='$(GTK3_LIBS)' \
		MAKEDIR='$(MAKEDIR)' \
		MAKENAME='$(MAKENAME)' \
		lib_tasks; \
		 ) \
	done
	@echo '' >> $(MAKENAME)
	@echo 'Append compile list...'
	@echo '#' >> $(MAKENAME)
	@echo '# Rules for routines' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	cat $(MAKENAME).depends >> $(MAKENAME)
	rm -f $(MAKEDIR)/Makefile.depends
	
	$(GMAKE) makeinstall \
		MAKENAME="$(MAKENAME)"
	$(GMAKE) makeclean \
		MAKENAME="$(MAKENAME)"

makeheaders:
	@echo '#' >> $(MAKENAME)
	@echo 'SHELL = /bin/sh' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '#  all:         compile programs for simulations' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# Compiler commands' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo CC=$(CC)               >> $(MAKENAME)
	@echo CXX=$(CXX)             >> $(MAKENAME)
	@echo AR=$(AR)               >> $(MAKENAME)
	@echo RANLIB=$(RANLIB) >> $(MAKENAME)
	@echo F90_LOCAL=$(F90_LOCAL) >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# Compiler options' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'OPTFLAGS = $(OPTFLAGS) $(COCOA_FLAG)' >> $(MAKENAME)
	@echo 'CXXFLAGS = $(CXXFLAGS) $(COCOA_FLAG)' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# Libralies and includes settting' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo 'C_INCLUDE = $(C_INCLUDE)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# zlib settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'ZLIB_CFLAGS = $(ZLIB_CFLAGS)' >> $(MAKENAME)
	@echo 'ZLIB_LIBS =   $(ZLIB_LIBS)'   >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# libpng settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'PNG_CFLAGS = $(PNG_CFLAGS)'   >> $(MAKENAME)
	@echo 'PNG_LIBS =    $(PNG_LIBS)'    >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# OpenGL settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'OPENGL_INC =  $(OPENGL_INC)'  >> $(MAKENAME)
	@echo 'OPENGL_LIBS = $(OPENGL_LIBRARIES)' >> $(MAKENAME)
	@echo 'OPTFLAGS_GL = $(OPTFLAGS_GL)' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# GLFW settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'GLFW_CFLAGS =  $(GLFW_CFLAGS)'         >> $(MAKENAME)
	@echo 'GLFW_LIBS =    $(GLFW_LIBS)'           >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# FFMPEG settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'FFMPEG_CFLAGS =  $(FFMPEG_CFLAGS)'         >> $(MAKENAME)
	@echo 'FFMPEG_LIBS =    $(FFMPEG_LIBS)'           >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# GTK+3 settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'GTK3_CFLAGS =  $(GTK3_CFLAGS) $(X_CFLAGS)' >> $(MAKENAME)
	@echo 'GTK3_LIBS =    $(GTK3_LIBS) $(X_LIBS)'     >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# GTK4 settings' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo 'GTK4_CFLAGS =  $(GTK4_CFLAGS) $(X_CFLAGS)' >> $(MAKENAME)
	@echo 'GTK4_LIBS =    $(GTK4_LIBS) $(X_LIBS)'     >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# -----------------------------------------------------------' >> $(MAKENAME)
	@echo '# -----------------------------------------------------------' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo '# Directory lists' >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo SRCDIR =   $(SRCDIR)  >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)
	@echo MAKEDIR =  $(MAKEDIR)  >> $(MAKENAME)
	@echo BUILDDIR = $(BUILDDIR) >> $(MAKENAME)
	@echo MHDDIR =   $(MHDDIR)   >> $(MAKENAME)
	@echo INSTDIR =  $(INSTDIR)  >> $(MAKENAME)
	@echo EXPDIR =   $(EXPDIR)  >> $(MAKENAME)
	@echo TESTDIR =  $(TESTDIR)  >> $(MAKENAME)
	@echo '#' >> $(MAKENAME)

makeinstall:
	@echo '#' >> $(MAKENAME)
	@echo '# ---  Rules for install  -------------------------------------' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo 'install:' >> $(MAKENAME)
	@echo '	if [ ! -d $$(INSTDIR) ]; then \'       >> $(MAKENAME)
	@echo '		mkdir $$(INSTDIR); \'              >> $(MAKENAME)
	@echo '	fi'                                   >> $(MAKENAME)
	@echo '	if [ ! -d $$(INSTDIR)/lib ]; then \'   >> $(MAKENAME)
	@echo '		mkdir $$(INSTDIR)/lib ; \'         >> $(MAKENAME)
	@echo '	fi'                                     >> $(MAKENAME)
	@echo '	if [ ! -d $$(INSTDIR)/bin ]; then \'     >> $(MAKENAME)
	@echo '		mkdir $$(INSTDIR)/bin; \'            >> $(MAKENAME)
	@echo '	fi'                                     >> $(MAKENAME)
	@echo '	if [ ! -d $$(INSTDIR)/include ]; then \' >> $(MAKENAME)
	@echo '		mkdir $$(INSTDIR)/include; \'        >> $(MAKENAME)
	@echo '	fi'                                     >> $(MAKENAME)
	@echo '	cp $(BUILDDIR)/*  $$(INSTDIR)/bin' >> $(MAKENAME)
#	@echo '	cp *.a  $$(INSTDIR)/lib'           >> $(MAKENAME)
#	@echo '	cp kemoviewer.h   $$(INSTDIR)/include' >> $(MAKENAME)
#	@echo '	cp *.mod  $$(INSTDIR)/include'     >> $(MAKENAME)

makeclean:
	@echo '#' >> $(MAKENAME)
	@echo '# --  Cleans  ----------------------------------' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo 'clean:' >> $(MAKENAME)
	@echo '	rm -f *.o ;'       >> $(MAKENAME)
	@echo '	rm -f *~ ;'        >> $(MAKENAME)
	@echo '	rm -f *.a *.L'     >> $(MAKENAME)
	@echo '	rm -f *.h'         >> $(MAKENAME)
	@echo '	rm -f GL'          >> $(MAKENAME)
	@echo '' >> $(MAKENAME)

clean:
	rm -f *~

distclean:
	rm -rf $(MAKEDIR) $(BUILDDIR)

