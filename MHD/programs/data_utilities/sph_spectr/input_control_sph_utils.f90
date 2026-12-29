!>@file   input_control_sph_utils.f90
!!@brief  module input_control_sph_utils
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for each isosurface
!!
!!@verbatim
!!      subroutine s_input_control_sph_utils                            &
!!     &         (ctl_file_name, spu_ctl, time_SHR, rj_fld, pwr)
!!        character(len = kchara), intent(in) :: ctl_file_name
!!        type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!!        type(time_step_param), intent(inout) :: time_SHR
!!        type(phys_data), intent(inout) :: rj_fld
!!        type(sph_mean_squares), intent(inout) :: pwr
!!@verbatim
      module input_control_sph_utils
!
      use m_precision
      use calypso_mpi
      use m_machine_parameter
      use t_step_parameter
      use t_ctl_data_4_sph_utils
      use t_phys_data
      use t_rms_4_sph_spectr
!
      implicit  none
!
      character (len = kchara), parameter, private                      &
     &        :: control_file_name='ctl_sph_transform'
!
      private :: bcast_control_data_sph_utils
      private :: bcast_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine s_input_control_sph_utils                              &
     &         (ctl_file_name, spu_ctl, time_SHR, rj_fld, pwr)
!
      use m_error_IDs
      use m_ctl_params_sph_utils
      use ctl_file_sph_utils_IO
!
      character(len = kchara), intent(in) :: ctl_file_name
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
      type(time_step_param), intent(inout) :: time_SHR
      type(phys_data), intent(inout) :: rj_fld
      type(sph_mean_squares), intent(inout) :: pwr
!
!
      if(my_rank .eq. 0) then
       call read_control_data_sph_utils(ctl_file_name, spu_ctl)
      end if
      call bcast_control_data_sph_utils(spu_ctl)
!
      if(spu_ctl%flag_sph_spec_util_ctl .eqv. .TRUE.) then
        call calypso_MPI_abort(ierr_file, 'control file is broken')
      end if
!
      call set_ctl_data_4_sph_utils(spu_ctl, time_SHR, rj_fld, pwr)
!
      end subroutine s_input_control_sph_utils
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine bcast_control_data_sph_utils(spu_ctl)
!
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_4_platform_ctl
      use bcast_4_sph_monitor_ctl
      use bcast_4_time_step_ctl
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!
!
      call bcast_ctl_data_4_platform(spu_ctl%plt)
      call bcast_ctl_data_4_platform(spu_ctl%org_plt)
      call bcast_FEM_mesh_control(spu_ctl%Fmesh_ctl)
!
      call bcast_sph_monitoring_ctl(spu_ctl%smonitor_ctl)
      call bcast_ctl_data_4_time_step(spu_ctl%tstep_ctl)
!
      call bcast_sph_trans_model_ctl(spu_ctl%spu_model_c)
      call bcast_sph_trans_params_ctl(spu_ctl%spu_file_c)
!
      call calypso_mpi_bcast_character(spu_ctl%block_name,              &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (spu_ctl%flag_sph_spec_util_ctl, 0)
!
      end subroutine bcast_control_data_sph_utils
!
! -----------------------------------------------------------------------
!
      subroutine bcast_sph_trans_model_ctl(spu_model_c)
!
      use calypso_mpi_int
      use bcast_4_field_ctl
      use bcast_control_arrays
!
      type(sph_spectr_util_model_ctl), intent(inout) :: spu_model_c
!
!
      call bcast_ctl_type_r1(spu_model_c%buoyancy_ratio_ctl)
      call bcast_ctl_type_r1(spu_model_c%thermal_buoyancy_ctl)
!
      call bcast_phys_data_ctl(spu_model_c%fld_ctl)
!
      call calypso_mpi_bcast_one_int(spu_model_c%i_sph_trans_model, 0)
!
      end subroutine bcast_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine bcast_sph_trans_params_ctl(spu_file_c)
!
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(sph_spectr_util_files_ctl), intent(inout) :: spu_file_c
!
!
      call bcast_ctl_type_c1(spu_file_c%zm_spec_file_head_ctl)
      call bcast_ctl_type_c1(spu_file_c%tave_ene_spec_head_ctl)
      call bcast_ctl_type_c1(spu_file_c%ene_spec_head_ctl)
      call bcast_ctl_type_c1(spu_file_c%vol_ene_spec_head_ctl)
!
      call calypso_mpi_bcast_character(spu_file_c%block_name,           &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (spu_file_c%flag_sph_util_file_ctl, 0)
!
      end subroutine bcast_sph_trans_params_ctl
!
! -----------------------------------------------------------------------
!
      end module input_control_sph_utils
