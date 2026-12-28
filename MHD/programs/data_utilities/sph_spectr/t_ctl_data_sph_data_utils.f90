!>@file   t_ctl_data_sph_data_utils.f90
!!@brief  module t_ctl_data_sph_data_utils
!!
!!@author H. Matsui
!!@date   Programmed  H. Matsui in Apr., 2010
!
!>@brief  control data to take difference of psectr data
!!
!!@verbatim
!!      subroutine init_spectr_util_control(hd_block, ctl)
!!      subroutine dealloc_spectr_util_control(ctl)
!!      subroutine bcast_spectr_util_control(ctl)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(spectr_data_util_ctl), intent(inout) :: ctl
!!
!!      subroutine read_spectr_util_control(hd_block, ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(spectr_data_util_ctl), intent(inout) :: ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_spectr_util_control(ctl, c_buf)
!!        type(spectr_data_util_ctl), intent(in) :: ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!  begin spectr_dat_util_ctl
!!    begin data_files_def
!!    begin time_step_ctl
!!
!!    begin file_definition
!!      org_sprctr_prefix        'flux_overline/spectr'
!!      sub_sprctr_prefix        'flux_barbar/spectr'
!!      out_sprctr_prefix        'direct_est/spectr'
!!
!!      org_sprctr_format        'merged_gz'
!!      sub_sprctr_format        'merged_gz'
!!      out_sprctr_format        'merged_gz'
!!    end file_definition
!!
!!    begin rename_field_ctl
!!      array field_to_rename   2
!!        field_to_rename     heat_flux    SGS_heat_flux
!!        field_to_rename     inertia      SGS_inertia
!!      end array field_to_rename
!!    end begin rename_field_ctl
!!  end spectr_dat_util_ctl
!!
!!@endverbatim
!
      module t_ctl_data_sph_data_utils
!
      use m_precision
!
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_time_steps
      use t_ctl_data_sph_diff_spectr
      use t_ctl_data_rename_sph_spec
!
      type spectr_data_util_ctl
        character(len = kchara) :: block_name = 'spectr_dat_util_ctl'
!>
!>        Structure for file settings
        type(platform_data_control) :: plt
!>        Structure for time stepping control
        type(time_data_control) :: tctl
        type(diff_spectrum_ctl) :: file_list
        type(rename_spectr_ctl) :: field_list
!
        logical :: flag_sph_data_util_ctl
      end type spectr_data_util_ctl
!
      character(len=kchara), parameter, private                         &
     &            :: hd_file_def = 'file_definition'
      character(len=kchara), parameter, private                         &
     &            :: hd_rename_def = 'rename_field_ctl'
      character(len=kchara), parameter, private                         &
     &            :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &            :: hd_time_step = 'time_step_ctl'
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine init_spectr_util_control(hd_block, ctl)
!
      use ctl_data_4_time_steps_IO
      use ctl_data_platforms_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(spectr_data_util_ctl), intent(inout) :: ctl
!
!
      ctl%block_name = hd_block
      call init_platforms_labels(hd_platform, ctl%plt)
      call init_ctl_time_step_label(hd_time_step, ctl%tctl)
      call init_diff_spectr_file_control(hd_file_def, ctl%file_list)
      call init_rename_spectr_control(hd_rename_def, ctl%field_list)
!
      end subroutine init_spectr_util_control
!
! -------------------------------------------------------------------
!
      subroutine dealloc_spectr_util_control(ctl)
!
      type(spectr_data_util_ctl), intent(inout) :: ctl
!
!
      call reset_diff_spectr_file_control(ctl%file_list)
      call dealloc_rename_spectr_control(ctl%field_list)
!
      call reset_control_platforms(ctl%plt)
      ctl%flag_sph_data_util_ctl = .FALSE.
!
      end subroutine dealloc_spectr_util_control
!
! -----------------------------------------------------------------------
!
      subroutine bcast_spectr_util_control(ctl)
!
      use calypso_mpi
      use calypso_mpi_char
      use calypso_mpi_logical
      use bcast_4_platform_ctl
      use bcast_4_time_step_ctl
      use transfer_to_long_integers
!
      type(spectr_data_util_ctl), intent(inout) :: ctl
!
!
      call bcast_diff_spectr_file_control(ctl%file_list)
      call bcast_rename_spectr_control(ctl%field_list)
!
      call bcast_ctl_data_4_platform(ctl%plt)
      call bcast_ctl_data_4_time_step(ctl%tctl)
!
      call calypso_mpi_bcast_one_logical(ctl%flag_sph_data_util_ctl, 0)
      call calypso_mpi_bcast_character(ctl%block_name,                  &
     &                                 cast_long(kchara), 0)
!
      end subroutine bcast_spectr_util_control
!
! -------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_spectr_util_control(hd_block, ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_4_time_steps_IO
      use ctl_block_platforms_IO
      use ctl_block_time_steps_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(spectr_data_util_ctl), intent(inout) :: ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!   2 begin time_step_ctl
!
      if(ctl%flag_sph_data_util_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_platforms(hd_platform, ctl%plt, c_buf)
        call read_control_time_step_data(hd_time_step, ctl%tctl, c_buf)
        call read_diff_spectr_file_control(hd_file_def,                 &
     &                                     ctl%file_list, c_buf)
        call read_rename_spectr_control(hd_rename_def,                  &
     &                                  ctl%field_list, c_buf)
      end do
      ctl%flag_sph_data_util_ctl = .TRUE.
!
      end subroutine read_spectr_util_control
!
! -------------------------------------------------------------------
!
      subroutine write_spectr_util_control(ctl, c_buf)
!
      use ctl_block_platforms_IO
      use ctl_block_time_steps_IO
      use write_control_elements
!
      type(spectr_data_util_ctl), intent(in) :: ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(ctl%flag_sph_data_util_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       ctl%block_name)
      call write_control_platforms(ctl%plt,              c_buf)
      call write_control_time_step_data(ctl%tctl,        c_buf)
      call write_diff_spectr_file_control(ctl%file_list, c_buf)
      call write_rename_spectr_control(ctl%field_list,   c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      ctl%block_name)
!
      end subroutine write_spectr_util_control
!
! -------------------------------------------------------------------
!
      end module  t_ctl_data_sph_data_utils
