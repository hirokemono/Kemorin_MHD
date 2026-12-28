!>@file   t_sph_trans_util_model_ctl.f90
!!@brief  module t_sph_trans_util_model_ctl
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for visualization controls
!!
!!@verbatim
!!      subroutine reset_sph_trans_model_ctl(spt_model_c)
!!      subroutine bcast_sph_trans_model_ctl(spt_model_c)
!!      subroutine init_sph_transfer_model_ctl(hd_block, spt_model_c)
!!      subroutine read_sph_transfer_model_ctl(hd_block,                &
!!     &                                       spt_model_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_trans_util_model_ctl), intent(inout) :: spt_model_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_transfer_model_ctl(spt_model_c, c_buf)
!!        type(sph_trans_util_model_ctl), intent(in) :: spt_model_c
!!        type(buffer_for_control), intent(inout) :: c_buf
!!@endverbatim
!
      module t_sph_trans_util_model_ctl
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_fields
      use t_ctl_data_4_time_steps
      use skip_comment_f
!
      implicit  none
!
      type sph_trans_util_model_ctl
        character(len = kchara) :: block_name
!>        Structure for field information control
        type(field_control) :: fld_ctl
!>        Structure for time stepping control
        type(time_data_control) :: t_ctl
!
        logical :: flag_sph_trans_model = .FALSE.
      end type sph_trans_util_model_ctl
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_phys_values =  'phys_values_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_time_step = 'time_step_ctl'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine reset_sph_trans_model_ctl(spt_model_c)
!
      type(sph_trans_util_model_ctl), intent(inout) :: spt_model_c
!
!
      call dealloc_phys_control(spt_model_c%fld_ctl)
!
      spt_model_c%flag_sph_trans_model = .FALSE.
!
      end subroutine reset_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine bcast_sph_trans_model_ctl(spt_model_c)
!
      use calypso_mpi
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_4_field_ctl
      use bcast_4_time_step_ctl
      use transfer_to_long_integers
!
      type(sph_trans_util_model_ctl), intent(inout) :: spt_model_c
!
!
      call bcast_phys_data_ctl(spt_model_c%fld_ctl)
      call bcast_ctl_data_4_time_step(spt_model_c%t_ctl)
!
      call calypso_mpi_bcast_character                                  &
     &   (spt_model_c%block_name, cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (spt_model_c%flag_sph_trans_model, 0)
!
      end subroutine bcast_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine init_sph_transfer_model_ctl(hd_block, spt_model_c)
!
      use ctl_data_4_time_steps_IO
      use ctl_block_time_steps_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_trans_util_model_ctl), intent(inout) :: spt_model_c
!
!
      spt_model_c%block_name = hd_block
      call init_ctl_time_step_label(hd_time_step, spt_model_c%t_ctl)
      call init_phys_data_ctl_label(hd_phys_values, spt_model_c%fld_ctl)
!
      end subroutine init_sph_transfer_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_transfer_model_ctl(hd_block,                  &
     &                                       spt_model_c, c_buf)
!
      use ctl_data_4_time_steps_IO
      use ctl_block_time_steps_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_trans_util_model_ctl), intent(inout) :: spt_model_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spt_model_c%flag_sph_trans_model) return
      call init_ctl_time_step_label(hd_time_step, spt_model_c%t_ctl)
      call init_phys_data_ctl_label(hd_phys_values, spt_model_c%fld_ctl)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_phys_data_control(hd_phys_values,                     &
     &                              spt_model_c%fld_ctl, c_buf)
        call read_control_time_step_data(hd_time_step,                  &
     &                                   spt_model_c%t_ctl, c_buf)
      end do
      spt_model_c%flag_sph_trans_model = .TRUE.
!
      end subroutine read_sph_transfer_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_transfer_model_ctl(spt_model_c, c_buf)
!
      use ctl_block_time_steps_IO
      use write_control_elements
!
      type(sph_trans_util_model_ctl), intent(in) :: spt_model_c
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(spt_model_c%flag_sph_trans_model .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       spt_model_c%block_name)
      call write_phys_data_control(spt_model_c%fld_ctl, c_buf)
      call write_control_time_step_data(spt_model_c%t_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      spt_model_c%block_name)
!
      end subroutine write_sph_transfer_model_ctl
!
! -----------------------------------------------------------------------
!
      end module t_sph_trans_util_model_ctl
