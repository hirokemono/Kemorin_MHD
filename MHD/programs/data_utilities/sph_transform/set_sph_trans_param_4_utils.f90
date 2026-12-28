!>@file   set_sph_trans_param_4_utils.f90
!!@brief  module set_sph_trans_param_4_utils
!!@author H. Matsui
!!@date Programmed in Oct., 2007
!
!>@brief  Control data of node monitoring
!!
!!@verbatim
!!      subroutine set_sph_utils_legendre_trans(spt_param_c, SPH_STR)
!!        type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
!!        type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!!      subroutine set_shell_radius_ctl_sph_util(spt_param_c, SPH_STR)
!!        type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
!!        type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!!      subroutine set_ctl_data_4_zm_trans(spt_param_c, SPH_STR)
!!        type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
!!        type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!!      subroutine set_impote_modes_for_sph_utils(spt_param_c, SPH_STR)
!!        type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
!!        type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!!      subroutine set_ctl_sph_utils_FEM_params(spt_param_c, FEM_STR)
!!        type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
!!        type(FEM_for_SPH_transforms), intent(inout) :: FEM_STR
!!@endverbatim
!
      module set_sph_trans_param_4_utils
!
      use m_precision
!
      use t_ctl_data_sph_trans_params
      use t_SPH_data_4_SPH_trans
      use t_FEM_data_4_SPH_trans
      use t_global_gauss_coefs
!
      implicit  none
!
!
      character(len = kchara), parameter, private                       &
     &                        :: zm_spec_file_head = 'zm_spectral'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine set_sph_utils_legendre_trans(spt_param_c, SPH_STR)
!
      use t_file_IO_parameter
      use m_machine_parameter
      use m_FFT_labels
!
      use skip_comment_f
!
      type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
      type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!
!
      if(spt_param_c%legendre_vector_len_ctl%iflag .gt. 0) then
        SPH_STR%trans_p%nvector_legendre                                &
     &          = spt_param_c%legendre_vector_len_ctl%intvalue
      else
        SPH_STR%trans_p%nvector_legendre = 0
      end if
!
      SPH_STR%WK_leg%id_legendre                                        &
     &      = set_legendre_trans_mode_ctl                               &
     &        (spt_param_c%Legendre_trans_loop_ctl%iflag,               &
     &         spt_param_c%Legendre_trans_loop_ctl%charavalue)
      SPH_STR%trans_p%iflag_FFT                                         &
     &     = set_fft_library_ctl(spt_param_c%FFT_lib_ctl%iflag,         &
     &                           spt_param_c%FFT_lib_ctl%charavalue)
!
      end subroutine set_sph_utils_legendre_trans
!
! -----------------------------------------------------------------------
!
      subroutine set_shell_radius_ctl_sph_util(spt_param_c, SPH_STR)
!
      type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
      type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!
!
      SPH_STR%cmb_radial_grp =  'CMB'
      if(spt_param_c%cmb_radial_grp_ctl%iflag .gt. 0) then
        SPH_STR%cmb_radial_grp                                          &
     &         = spt_param_c%cmb_radial_grp_ctl%charavalue
      end if
      SPH_STR%icb_radial_grp = 'ICB'
      if(spt_param_c%icb_radial_grp_ctl%iflag .gt. 0) then
        SPH_STR%icb_radial_grp                                          &
     &         = spt_param_c%icb_radial_grp_ctl%charavalue
      end if
!
      call set_ctl_4_global_gauss_coefs                                 &
     &   (spt_param_c%gauss_sph_fhead_ctl, SPH_STR%d_gauss)
!
      end subroutine set_shell_radius_ctl_sph_util
!
! -----------------------------------------------------------------------
!
      subroutine set_ctl_data_4_zm_trans(spt_param_c, SPH_STR)
!
      type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
      type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!
!
      SPH_STR%fst_file_IO%file_prefix = zm_spec_file_head
      if(spt_param_c%zm_spec_file_head_ctl%iflag .gt. 0) then
        SPH_STR%fst_file_IO%file_prefix                                 &
     &             = spt_param_c%zm_spec_file_head_ctl%charavalue
      end if
!
      end subroutine set_ctl_data_4_zm_trans
!
! -----------------------------------------------------------------------
!
      subroutine set_impote_modes_for_sph_utils(spt_param_c, SPH_STR)
!
      use t_work_4_sph_trans
!
      type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
      type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!
!
      if(spt_param_c%import_mode_ctl%iflag .gt. 0) then
        call set_import_table_ctl                                       &
     &    (spt_param_c%import_mode_ctl%charavalue, SPH_STR%trans_p)
      end if
!
      end subroutine set_impote_modes_for_sph_utils
!
! -----------------------------------------------------------------------
!
      subroutine set_ctl_sph_utils_FEM_params(spt_param_c, FEM_STR)
!
      type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
      type(FEM_for_SPH_transforms), intent(inout) :: FEM_STR
!
!
      if(spt_param_c%zonal_udt_head_ctl%iflag .gt. 0) then
        FEM_STR%zonal_ucd_param%file_prefix                             &
     &       = spt_param_c%zonal_udt_head_ctl%charavalue
      end if
      FEM_STR%zonal_ucd_param%iflag_format                              &
     &       = FEM_STR%ucd_file_IO%iflag_format
!
      end subroutine set_ctl_sph_utils_FEM_params
!
! -----------------------------------------------------------------------
!
      end module set_sph_trans_param_4_utils
