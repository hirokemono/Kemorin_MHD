!>@file   bcast_control_data_vizs.f90
!!@brief  module bcast_control_data_vizs
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for visualization controls
!!
!!@verbatim
!!      subroutine bcast_viz_controls(viz_ctls)
!!       type(visualization_controls), intent(inout) :: viz_ctls
!!@endverbatim
      module bcast_control_data_vizs
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_vizs
      use calypso_mpi
!
      implicit  none
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine bcast_viz_controls(viz_ctls)
!
      use transfer_to_long_integers
      use calypso_mpi_char
      use calypso_mpi_int
      use bcast_control_arrays
      use bcast_section_control_data
      use bcast_maps_control_data
      use bcast_ctl_data_field_line
      use bcast_ctl_data_vol_repart
      use bcast_control_data_pvrs
!
      type(visualization_controls), intent(inout) :: viz_ctls
!
!
      call bcast_control_vol_repart(viz_ctls%repart_ctl)
!
      call bcast_files_4_psf_ctl(viz_ctls%psf_ctls)
      call bcast_files_4_iso_ctl(viz_ctls%iso_ctls)
      call bcast_files_4_map_ctl(viz_ctls%map_ctls)
      call bcast_files_4_pvr_ctl(viz_ctls%pvr_ctls)
      call bcast_files_4_fline_ctl(viz_ctls%fline_ctls)
      call bcast_lic_pvr_ctl_array(viz_ctls%lic_pvr_ctls)
!
      call bcast_ctl_type_r1(viz_ctls%delta_t_psf_v_ctl)
      call bcast_ctl_type_r1(viz_ctls%delta_t_iso_v_ctl)
      call bcast_ctl_type_r1(viz_ctls%delta_t_map_v_ctl)
      call bcast_ctl_type_r1(viz_ctls%delta_t_pvr_v_ctl)
      call bcast_ctl_type_r1(viz_ctls%delta_t_fline_v_ctl)
      call bcast_ctl_type_r1(viz_ctls%delta_t_lic_v_ctl)
      call bcast_ctl_type_r1(viz_ctls%delta_t_ucd_v_ctl)
!
      call bcast_ctl_type_i1(viz_ctls%i_step_psf_v_ctl)
      call bcast_ctl_type_i1(viz_ctls%i_step_iso_v_ctl)
      call bcast_ctl_type_i1(viz_ctls%i_step_map_v_ctl)
      call bcast_ctl_type_i1(viz_ctls%i_step_pvr_v_ctl)
      call bcast_ctl_type_i1(viz_ctls%i_step_lic_v_ctl)
      call bcast_ctl_type_i1(viz_ctls%i_step_fline_v_ctl)
      call bcast_ctl_type_i1(viz_ctls%i_step_ucd_v_ctl)
!
      call bcast_ctl_type_c1(viz_ctls%output_field_file_fmt_ctl)
!
      call calypso_mpi_bcast_character(viz_ctls%fname_vol_repart_ctl,   &
     &                                 cast_long(kchara), 0)
!
      call calypso_mpi_bcast_character                                  &
     &   (viz_ctls%block_name, cast_long(kchara), 0)
      call calypso_mpi_bcast_one_int(viz_ctls%i_viz_control, 0)
!
      end subroutine bcast_viz_controls
!
!  ---------------------------------------------------------------------
!
      end module bcast_control_data_vizs
