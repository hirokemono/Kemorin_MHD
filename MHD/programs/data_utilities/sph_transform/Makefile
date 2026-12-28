#
#
#

SPH_TRANSFORM_DIR = $$(DATA_UTILS_DIR)/sph_transform

TARGET_SPH_TRANS =         sph_transform
TARGET_GAUSS_B_TRANS =     sph_gauss_back_trans
TARGET_ZMEAN_TRANS =       zonal_mean_transform
TARGET_PICK_ZM_FLD_SPH =   pick_zonal_mean_sph_fld
TARGET_ZRMS_SPH_DATA =     zonal_rms_sph_grid

TARGET_ZMEAN_STREAM =      sph_zm_streamfunc
TARGET_ZMEAN_KENE =        sph_zm_kinetic_energies

SOURCES = $(shell ls *.f90)

MOD_SPH_TRANSFORM = \
m_SPH_transforms.o \
\
t_ctl_data_4_sph_trans.o \
t_ctl_data_sph_trans_params.o \
t_ctl_data_strns_util_mdl.o \
t_ctl_params_sph_trans.o  \
t_phys_name_4_sph_trans.o \
t_FEM_data_4_SPH_trans.o \
t_SPH_data_4_SPH_trans.o \
t_global_gauss_coefs.o \
copy_all_spec_4_sph_trans.o \
copy_all_field_4_sph_trans.o \
set_sph_trans_param_4_utils.o \
ctl_data_sph_trans_IO.o \
input_controls_sph_trans.o \
sph_transfer_all_field.o


MOD_SPH_TRANS = \
'$$(MOD_SPH_TRANSFORM)' \
\
analyzer_sph_transform.o \
FEM_analyzer_sph_trans.o \
SPH_analyzer_sph_trans.o \
main_sph_transform.o

MOD_GAUSS_B_TRANS = \
'$$(MOD_SPH_TRANSFORM)' \
\
analyzer_gauss_back_trans.o \
FEM_analyzer_back_trans.o \
SPH_analyzer_gauss_b_trans.o \
t_control_data_all_vizs.o  \
main_gauss_back_trans.o

MOD_ZM_F_TRANS = \
'$$(MOD_SPH_TRANSFORM)' \
\
analyzer_zm_transform.o \
SPH_analyzer_sph_trans.o \
FEM_analyzer_sph_trans.o \
main_zm_transform.o

MOD_ZMEAN_STREAM = \
'$$(MOD_SPH_TRANSFORM)' \
\
main_zm_streamfunc.o \
analyzer_zm_streamfunc.o \
FEM_analyzer_back_trans.o \
SPH_analyzer_back_trans_old.o \
SPH_analyzer_zm_streamfunc.o

MOD_PICK_ZM_FLD_SPH = \
'$$(MOD_SPH_TRANSFORM)' \
\
FEM_analyzer_sph_trans.o \
FEM_analyzer_back_trans.o \
SPH_analyzer_sph_trans.o \
SPH_analyzer_back_trans_old.o \
\
analyzer_zm_sph_field.o \
t_control_data_all_vizs.o  \
main_zm_sph_field.o


MOD_ZRMS_SPH_SPEC = \
'$$(MOD_SPH_TRANSFORM)' \
\
FEM_analyzer_sph_trans.o \
FEM_analyzer_back_trans.o \
SPH_analyzer_sph_trans.o \
SPH_analyzer_back_trans_old.o \
\
t_control_data_all_vizs.o  \
analyzer_zonal_rms_sph.o \
main_zonal_rms_sph.o

MOD_ZMEAN_KENE = \
'$$(MOD_SPH_TRANSFORM)' \
\
main_zm_kinetic_energy.o \
analyzer_zm_kinetic_energy.o \
FEM_analyzer_back_trans.o \
SPH_analyzer_back_trans_old.o \
SPH_analyzer_zm_energies.o


#
#  ------------------------------------------------------------------
#

dir_list:
	@echo 'SPH_TRANSFORM_DIR = $(SPH_TRANSFORM_DIR)'     >> $(MAKENAME)

target_list:
	@echo 'TARGET_SPH_TRANS =       $$(SPH_UTIL_BINDIR)/$(TARGET_SPH_TRANS)'       \
	>> $(MAKENAME)
	@echo 'TARGET_GAUSS_B_TRANS =   $$(SPH_UTIL_BINDIR)/$(TARGET_GAUSS_B_TRANS)'   \
	>> $(MAKENAME)
	@echo 'TARGET_ZMEAN_STREAM =    $$(SPH_UTIL_BINDIR)/$(TARGET_ZMEAN_STREAM)'    \
	>> $(MAKENAME)
	@echo 'TARGET_ZMEAN_TRANS =     $$(SPH_UTIL_BINDIR)/$(TARGET_ZMEAN_TRANS)'     \
	>> $(MAKENAME)
	@echo 'TARGET_PICK_ZM_FLD_SPH = $$(SPH_UTIL_BINDIR)/$(TARGET_PICK_ZM_FLD_SPH)' \
	>> $(MAKENAME)
	@echo 'TARGET_ZRMS_SPH_DATA =   $$(SPH_UTIL_BINDIR)/$(TARGET_ZRMS_SPH_DATA)'   \
	>> $(MAKENAME)
	@echo 'TARGET_ZMEAN_KENE =      $$(SPH_UTIL_BINDIR)/$(TARGET_ZMEAN_KENE)'      \
	>> $(MAKENAME)

target_task:
	@echo sph_trans: \
	'$$(TARGET_SPH_TRANS)'   \
	'$$(TARGET_GAUSS_B_TRANS)      $$(TARGET_ZMEAN_TRANS)'   \
	'$$(TARGET_PICK_ZM_FLD_SPH)    $$(TARGET_ZRMS_SPH_DATA)' \
    '$$(TARGET_ZMEAN_STREAM)       $$(TARGET_ZMEAN_KENE)'    >> $(MAKENAME)
	@echo >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_SPH_TRANS)': '$$(MOD_SPH_TRANS)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_SPH_TRANS)' \
	'$$(MOD_SPH_TRANS)' \
	'-L. $$(LIBS_SPH_UTIL)' \
	'$$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_GAUSS_B_TRANS):  $$(MOD_GAUSS_B_TRANS)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_GAUSS_B_TRANS)' \
	'$$(MOD_GAUSS_B_TRANS)' \
	'-L. $$(LIBS_SPH_UTIL)' \
	'$$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_ZMEAN_TRANS)': '$$(MOD_ZM_F_TRANS)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_ZMEAN_TRANS)' \
	'$$(MOD_ZM_F_TRANS)' \
	'-L. $$(LIBS_SPH_UTIL)' \
	'$$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_ZMEAN_STREAM)': '$$(MOD_ZMEAN_STREAM)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_ZMEAN_STREAM)' \
	'$$(MOD_ZMEAN_STREAM)' \
	'-L. $$(LIBS_SPH_UTIL)' \
	'$$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_PICK_ZM_FLD_SPH)': '$$(MOD_PICK_ZM_FLD_SPH)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_PICK_ZM_FLD_SPH)' \
	'$$(MOD_PICK_ZM_FLD_SPH)' \
	'-L. $$(LIBS_SPH_UTIL)' \
	'$$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_ZRMS_SPH_DATA)': '$$(MOD_ZRMS_SPH_SPEC)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_ZRMS_SPH_DATA)' \
	'$$(MOD_ZRMS_SPH_SPEC)' \
	'-L. $$(LIBS_SPH_UTIL)  $$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)
	@echo '$$(TARGET_ZMEAN_KENE)': '$$(MOD_ZMEAN_KENE)' \
	'$$(LIB_FILES_SPH_UTIL)' \
	>> $(MAKENAME)
	@echo '	''$$(F90)' '$$(F90OPTFLAGS)' '$$(F90CPPFLAGS)' \
	-o '$$(TARGET_ZMEAN_KENE)' \
	'$$(MOD_ZMEAN_KENE)' \
	'-L. $$(LIBS_SPH_UTIL)' \
	'$$(F90LIBS)' >> $(MAKENAME)
	@echo '' >> $(MAKENAME)


lib_name:

mod_list:
	@echo  MOD_SPH_TRANSFORM=  \\   >> $(MAKENAME)
	@echo  $(MOD_SPH_TRANSFORM)     >> $(MAKENAME)
	@echo  MOD_SPH_TRANS=  \\       >> $(MAKENAME)
	@echo  $(MOD_SPH_TRANS)         >> $(MAKENAME)
	@echo  MOD_GAUSS_B_TRANS=  \\   >> $(MAKENAME)
	@echo  $(MOD_GAUSS_B_TRANS)     >> $(MAKENAME)
	@echo  MOD_ZM_F_TRANS=  \\      >> $(MAKENAME)
	@echo  $(MOD_ZM_F_TRANS)        >> $(MAKENAME)
	@echo  MOD_ZMEAN_STREAM=  \\    >> $(MAKENAME)
	@echo  $(MOD_ZMEAN_STREAM)      >> $(MAKENAME)
	@echo  MOD_PICK_ZM_FLD_SPH=  \\ >> $(MAKENAME)
	@echo  $(MOD_PICK_ZM_FLD_SPH)   >> $(MAKENAME)
	@echo  MOD_ZRMS_SPH_SPEC=  \\   >> $(MAKENAME)
	@echo  $(MOD_ZRMS_SPH_SPEC)     >> $(MAKENAME)
	@echo  MOD_ZMEAN_KENE=  \\      >> $(MAKENAME)
	@echo  $(MOD_ZMEAN_KENE)        >> $(MAKENAME)

depends:
	@$(MAKE_MOD_DEP) $(MAKENAME).depends '$$(SPH_TRANSFORM_DIR)' $(SOURCES)
