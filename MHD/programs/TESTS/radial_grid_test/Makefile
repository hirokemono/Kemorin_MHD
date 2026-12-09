#
#
#
RADIAL_GRID_TEST_DIR =    $$(TESTS_DIR)/radial_grid_test
TARGET_RADIAL_GRID_TEST = $$(TEST_BUILD_DIR)/test_radial_grid
TARGETS = 

SOURCES = $(shell ls *.f90)
MOD_RADIAL_GRID_TEST = $(addsuffix .o,$(basename $(SOURCES)) )

LIBS_R_GRID_TEST = \
'$$(LIB_PARA)'     \
'$$(LIB_MESH)'

LIB_FILES_R_GRID_TEST = \
'$$(LIB_PARA_FILE)'     \
'$$(LIB_MESH_FILE)'

#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'RADIAL_GRID_TEST_DIR = $(RADIAL_GRID_TEST_DIR)' >> $(MAKENAME)

target_list:
	@echo 'TARGET_RADIAL_GRID_TEST = $(TARGET_RADIAL_GRID_TEST)' >> $(MAKENAME)
	@echo >> $(MAKENAME)

target_task:
	@echo '$$(TARGET_RADIAL_GRID_TEST)': \
	'$$(MOD_RADIAL_GRID_TEST) $$(LIB_FILES_R_GRID_TEST)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_RADIAL_GRID_TEST)' \
	'$$(MOD_RADIAL_GRID_TEST)' \
	'-L. $$(LIBS_R_GRID_TEST) $$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)


lib_name:
	@echo  LIBS_R_GRID_TEST=  \\          >> $(MAKENAME)
	@echo  $(LIBS_R_GRID_TEST)            >> $(MAKENAME)
	@echo  LIB_FILES_R_GRID_TEST=  \\     >> $(MAKENAME)
	@echo  $(LIB_FILES_R_GRID_TEST)       >> $(MAKENAME)
	@echo  '#' >> $(MAKENAME)

lib_tasks:

mod_list:
	@echo  MOD_RADIAL_GRID_TEST=  \\ >> $(MAKENAME)
	@echo  $(MOD_RADIAL_GRID_TEST)   >> $(MAKENAME)
	@echo   >> $(MAKENAME)

depends:
	@$(MAKE_MOD_DEP) $(MAKENAME).depends '$$(RADIAL_GRID_TEST_DIR)' $(SOURCES)

clean:
	rm -f *.o *.mod *~ *.par *.diag *.a

distclean: clean
