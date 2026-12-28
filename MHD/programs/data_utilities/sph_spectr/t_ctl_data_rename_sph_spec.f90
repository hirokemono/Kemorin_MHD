!>@file   t_ctl_data_rename_sph_spec.f90
!!@brief  module t_ctl_data_rename_sph_spec
!!
!!@author H. Matsui
!!@date   Programmed  H. Matsui in Apr., 2010
!
!>@brief  control data to take difference of psectr data
!!
!!@verbatim
!!      subroutine init_rename_spectr_control(hd_block, field_list)
!!      subroutine dealloc_rename_spectr_control(field_list)
!!      subroutine bcast_rename_spectr_control(field_list)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(rename_spectr_ctl), intent(inout) :: field_list
!!
!!      subroutine read_rename_spectr_control(hd_block,                 &
!!     &                                      field_list, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(rename_spectr_ctl), intent(inout) :: field_list
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_rename_spectr_control(field_list, c_buf)
!!        type(rename_spectr_ctl), intent(in) :: field_list
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!    begin rename_field_ctl
!!      array field_to_rename
!!        field_to_rename     heat_flux    SGS_heat_flux
!!        field_to_rename     inertia      SGS_inertia
!!      end array field_to_rename
!!    end begin rename_field_ctl
!!
!!@endverbatim
!
      module t_ctl_data_rename_sph_spec
!
      use m_precision
!
      use t_read_control_elements
      use t_control_array_character2
      use t_ctl_data_sph_diff_spectr
!
      type rename_spectr_ctl
        character(len = kchara) :: block_name = 'rename_field_ctl'
!
        type(ctl_array_c2) :: field_to_rename_ctl
!
        logical :: flag_rename_spec_ctl
      end type rename_spectr_ctl
!
      character(len=kchara), parameter, private                         &
     &      :: hd_field_to_rename =     'field_to_rename'
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine init_rename_spectr_control(hd_block, field_list)
!
      character(len=kchara), intent(in) :: hd_block
      type(rename_spectr_ctl), intent(inout) :: field_list
!
!
      field_list%block_name = hd_block
      call init_chara2_ctl_array_label(hd_field_to_rename,              &
     &                                 field_list%field_to_rename_ctl)
!
      end subroutine init_rename_spectr_control
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_rename_spectr_control(field_list)
!
      type(rename_spectr_ctl), intent(inout) :: field_list
!
      call dealloc_control_array_c2(field_list%field_to_rename_ctl)
      field_list%flag_rename_spec_ctl = .FALSE.
!
      end subroutine dealloc_rename_spectr_control
!
! -----------------------------------------------------------------------
!
      subroutine bcast_rename_spectr_control(field_list)
!
      use calypso_mpi
      use calypso_mpi_char
      use calypso_mpi_logical
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(rename_spectr_ctl), intent(inout) :: field_list
!
!
      call bcast_ctl_array_c2(field_list%field_to_rename_ctl)
!
      call calypso_mpi_bcast_one_logical                                &
     &   (field_list%flag_rename_spec_ctl, 0)
      call calypso_mpi_bcast_character                                  &
     &   (field_list%block_name, cast_long(kchara), 0)
!
      end subroutine bcast_rename_spectr_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_rename_spectr_control(hd_block,                   &
     &                                      field_list, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(rename_spectr_ctl), intent(inout) :: field_list
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(field_list%flag_rename_spec_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c2(c_buf%id_file, hd_field_to_rename,   &
     &                           field_list%field_to_rename_ctl, c_buf)
      end do
      field_list%flag_rename_spec_ctl = .TRUE.
!
      end subroutine read_rename_spectr_control
!
! -----------------------------------------------------------------------
!
      subroutine write_rename_spectr_control(field_list, c_buf)
!
      use write_control_elements
!
      type(rename_spectr_ctl), intent(in) :: field_list
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(field_list%flag_rename_spec_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       field_list%block_name)
      call write_control_array_c2(c_buf%id_file, c_buf%level,           &
     &                            field_list%field_to_rename_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      field_list%block_name)
!
      end subroutine write_rename_spectr_control
!
! -----------------------------------------------------------------------
!
      end module  t_ctl_data_rename_sph_spec
