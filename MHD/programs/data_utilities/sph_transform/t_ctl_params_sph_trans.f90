!>@file   t_ctl_params_sph_trans.f90
!!@brief  module t_ctl_params_sph_trans
!!
!!@author H. Matsui
!!@date Programmed in Oct., 2007
!
!>@brief  Control data of node monitoring
!!
!!@verbatim
!!      subroutine set_control_sph_fwd_trans(spt_ctl, time_STR,         &
!!     &          SPH_TRNS, FEM_STR, SPH_STR)
!!      subroutine s_set_ctl_data_4_sph_trans(spt_ctl, time_STR,        &
!!     &          SPH_TRNS, FEM_STR, SPH_STR)
!!      subroutine set_ctl_data_4_pick_zm(spt_ctl, zm_source_file_param)
!!        type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!!        type(time_step_param), intent(inout) :: time_STR
!!        type(FEM_for_SPH_transforms), intent(inout) :: FEM_STR
!!        type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
!!        type(SPH_mesh_field_data), intent(inout) :: SPH_TRNS
!!@endverbatim
!
      module t_ctl_params_sph_trans
!
      use m_precision
      use calypso_mpi
!
      use t_step_parameter
      use t_global_gauss_coefs
      use t_rms_4_sph_spectr
      use t_file_IO_parameter
      use t_IO_step_parameter
      use t_VIZ_step_parameter
      use t_legendre_trans_select
      use t_ctl_data_4_sph_trans
      use t_work_4_sph_trans
      use t_FEM_data_4_SPH_trans
      use t_SPH_data_4_SPH_trans
      use t_ctl_params_gen_sph_shell
      use t_sph_grid_maker_in_sim
      use t_SPH_mesh_field_data
!
      implicit  none
!
!
!>      Increment for mean square data
      type(IO_step_param), save, private  :: rms_step_STR
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine set_control_sph_fwd_trans(spt_ctl, time_STR,           &
     &          SPH_TRNS, FEM_STR, SPH_STR)
!
      use t_work_4_sph_trans
!
      use m_FFT_selector
      use m_FFT_labels
      use m_legendre_transform_list
!
      use set_field_data_w_SGS
      use set_control_platform_item
      use set_control_platform_data
      use set_ctl_4_shell_grids
      use parallel_ucd_IO_select
      use set_sph_trans_param_4_utils
!
      use sel_spherical_SRs
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(time_step_param), intent(inout) :: time_STR
      type(FEM_for_SPH_transforms), intent(inout) :: FEM_STR
      type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
      type(SPH_mesh_field_data), intent(inout) :: SPH_TRNS
!
      integer(kind = kint) :: ierr
!
!
      call turn_off_debug_flag_by_ctl(my_rank, spt_ctl%plt)
      call set_control_smp_def(my_rank, spt_ctl%plt)
!
      call set_control_sph_mesh(spt_ctl%plt, spt_ctl%Fmesh_ctl,         &
     &    SPH_STR%sph_file_param, FEM_STR%mesh_file_IO,                 &
     &    SPH_STR%sph_file_IO, SPH_STR%FEM_mesh_flags)
      call set_control_restart_file_def                                 &
     &   (spt_ctl%plt, SPH_STR%fst_file_IO)
      call set_merged_ucd_file_define(spt_ctl%plt,                      &
     &                                FEM_STR%ucd_file_IO)
!
!   setting for spherical transform
!
      call set_sph_utils_legendre_trans(spt_ctl%spt_param_c,  SPH_STR)
      call set_shell_radius_ctl_sph_util(spt_ctl%spt_param_c, SPH_STR)
!
      call set_impote_modes_for_sph_utils(spt_ctl%spt_param_c, SPH_STR)
!
!      stepping parameter
!
      call set_fixed_time_step_params                                   &
     &   (spt_ctl%t_ctl, time_STR, ierr, e_message)
      call viz_fixed_time_step_params                                   &
     &   (time_STR%init_d%dt, spt_ctl%t_ctl, FEM_STR%viz_step)
      call copy_delta_t(time_STR%init_d, time_STR%time_d)
!
      call output_step_4_fixed_step_ctl(ione, time_STR%time_d%dt,       &
     &    spt_ctl%t_ctl%i_step_check_ctl,                               &
     &    spt_ctl%t_ctl%delta_t_check_ctl, rms_step_STR)
!
!   set physical values
!
      if(iflag_debug .ge. iflag_routine_msg) write(*,*)                 &
     &        'Spectr field data names:'
      call set_SGS_field_control(.TRUE., spt_ctl%fld_ctl%field_ctl,     &
     &                           SPH_TRNS%fld, ierr)
      if(iflag_debug .ge. iflag_routine_msg) write(*,*)                 &
     &        'Grid field data names:'
      call set_SGS_field_control(.TRUE., spt_ctl%fld_ctl%field_ctl,     &
     &                           FEM_STR%field, ierr)
!
!   set spherical shell parameters
      call set_ctl_4_sph_grid_maker(nprocs, spt_ctl%psph_ctl,           &
     &    spt_ctl%plt%sph_file_prefix, SPH_STR%sph_file_param,          &
     &    SPH_TRNS%sph_maker, ierr)
      call dealloc_phys_control(spt_ctl%fld_ctl)
!
      end subroutine set_control_sph_fwd_trans
!
! -----------------------------------------------------------------------
!
      subroutine s_set_ctl_data_4_sph_trans(spt_ctl, time_STR,          &
     &          SPH_TRNS, FEM_STR, SPH_STR)
!
      use t_file_IO_parameter
!
      use m_machine_parameter
      use m_FFT_selector
      use m_FFT_labels
      use m_legendre_transform_list
!
      use set_field_data_w_SGS
      use set_control_platform_item
      use set_control_platform_data
      use set_sph_trans_param_4_utils
!
      use m_default_file_prefix
      use skip_comment_f
      use parallel_ucd_IO_select
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(time_step_param), intent(inout) :: time_STR
      type(FEM_for_SPH_transforms), intent(inout) :: FEM_STR
      type(SPH_for_SPH_transforms), intent(inout) :: SPH_STR
      type(SPH_mesh_field_data), intent(inout) :: SPH_TRNS
!
      integer(kind = kint) :: ierr, iflag
!
!
      call turn_off_debug_flag_by_ctl(my_rank, spt_ctl%plt)
      call set_control_smp_def(my_rank, spt_ctl%plt)
!
      call set_control_sph_mesh(spt_ctl%plt, spt_ctl%Fmesh_ctl,         &
     &    SPH_STR%sph_file_param, FEM_STR%mesh_file_IO,                 &
     &    SPH_STR%sph_file_IO, SPH_STR%FEM_mesh_flags)
      call set_control_restart_file_def                                 &
     &   (spt_ctl%plt, SPH_STR%fst_file_IO)
      call set_merged_ucd_file_define(spt_ctl%plt, FEM_STR%ucd_file_IO)
!
      call set_ctl_parallel_file_w_def(def_org_sph_rj_head,             &
     &    spt_ctl%org_plt%mesh_file_prefix,                             &
     &    spt_ctl%org_plt%mesh_file_fmt_ctl, SPH_STR%org_rj_file_IO)
      call set_ctl_parallel_file_w_def(def_org_rst_header,              &
     &    spt_ctl%org_plt%mesh_file_prefix,                             &
     &    spt_ctl%org_plt%mesh_file_fmt_ctl, SPH_STR%org_rst_file_IO)
      call set_ctl_parallel_file_w_def(def_org_ucd_header,              &
     &    spt_ctl%org_plt%mesh_file_prefix,                             &
     &    spt_ctl%org_plt%mesh_file_fmt_ctl, FEM_STR%org_ucd_file_IO)
!
!   using rstart data for spherical dynamo
!
      iflag = SPH_STR%org_rj_file_IO%iflag_IO                           &
     &       * SPH_STR%org_rst_file_IO%iflag_IO
      if(iflag .gt. 0) then
        SPH_STR%fst_file_IO%file_prefix                                 &
     &       = SPH_STR%org_rst_file_IO%file_prefix
      end if
!
!   setting for spherical transform
!
      call set_sph_utils_legendre_trans(spt_ctl%spt_param_c,  SPH_STR)
      call set_shell_radius_ctl_sph_util(spt_ctl%spt_param_c, SPH_STR)
!
!     file header for reduced data
!
      call set_ctl_sph_utils_FEM_params(spt_ctl%spt_param_c, FEM_STR)
!
!    file header for field data
!
      call set_ctl_data_4_zm_trans(spt_ctl%spt_param_c, SPH_STR)
!
!      stepping parameter
!
      call set_fixed_time_step_params                                   &
     &   (spt_ctl%t_ctl, time_STR, ierr, e_message)
      call viz_fixed_time_step_params                                   &
     &   (time_STR%init_d%dt, spt_ctl%t_ctl, FEM_STR%viz_step)
      call copy_delta_t(time_STR%init_d, time_STR%time_d)
!
      call output_step_4_fixed_step_ctl(ione, time_STR%time_d%dt,       &
     &    spt_ctl%t_ctl%i_step_check_ctl,                               &
     &    spt_ctl%t_ctl%delta_t_check_ctl, rms_step_STR)
!
!   set physical values
!
      if(iflag_debug .ge. iflag_routine_msg) write(*,*)                 &
     &        'Spectr field data names:'
      call set_SGS_field_control(.TRUE., spt_ctl%fld_ctl%field_ctl,     &
     &                           SPH_TRNS%fld, ierr)
      if(iflag_debug .ge. iflag_routine_msg) write(*,*)                 &
     &        'Grid field data names:'
      call set_SGS_field_control(.TRUE., spt_ctl%fld_ctl%field_ctl,     &
     &                           FEM_STR%field, ierr)
!
!   set spherical shell parameters
      call set_ctl_4_sph_grid_maker(nprocs, spt_ctl%psph_ctl,           &
     &    spt_ctl%plt%sph_file_prefix, SPH_STR%sph_file_param,          &
     &    SPH_TRNS%sph_maker, ierr)
      call dealloc_phys_control(spt_ctl%fld_ctl)
!
      end subroutine s_set_ctl_data_4_sph_trans
!
! -----------------------------------------------------------------------
!
      subroutine set_ctl_data_4_pick_zm(spt_ctl, FEM_STR)
!
      type(spherical_transform_util_ctl), intent(in) :: spt_ctl
      type(FEM_for_SPH_transforms), intent(inout) :: FEM_STR
!
!
      if(spt_ctl%plt%field_file_prefix%iflag .eq. 0) return
      FEM_STR%zm_ucd_input_file%file_prefix                             &
     &              = spt_ctl%plt%field_file_prefix%charavalue
!
      end subroutine set_ctl_data_4_pick_zm
!
! -----------------------------------------------------------------------
!
      end module t_ctl_params_sph_trans
