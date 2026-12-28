!>@file   t_ctl_data_3d_filter.f90
!!@brief  module t_ctl_data_3d_filter
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief control data for 3D filter functions
!!
!!@verbatim
!!      subroutine init_filter_area_ctl(hd_block, fil_area_c)
!!      subroutine read_filter_area_ctl(hd_block, fil_area_c, c_buf)
!!        type(filter_3d_area_ctl), intent(inout) :: fil_area_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine read_filter_area_ctl                                 &
!!     &         (id_control, hd_block, fil_area_c, c_buf)
!!      subroutine write_filter_area_ctl(fil_area_c, c_buf)
!!        type(filter_3d_area_ctl), intent(in) :: fil_area_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
      module t_ctl_data_3d_filter
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use skip_comment_f
!
      implicit  none
!
!
      type filter_3d_area_ctl
        character(len = kchara) :: block_name
!>        Structure for filtering groups
!!@n        filter_area_ctl%c_tbl: Name of force
        type(ctl_array_chara) :: filter_area_ctl
!
        logical :: flag_filter_area_ctl = .FALSE.
      end type filter_3d_area_ctl
!
      character(len=kchara), parameter, private                         &
     &         :: hd_filter_area = 'filter_ele_grp_ctl'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_filter_area_ctl(fil_area_c)
!
      type(filter_3d_area_ctl), intent(inout) :: fil_area_c
!
!
      call dealloc_control_array_chara(fil_area_c%filter_area_ctl)
      fil_area_c%flag_filter_area_ctl = .FALSE.
!
      end subroutine dealloc_filter_area_ctl
!
!   --------------------------------------------------------------------
!
      subroutine bcast_filter_area_ctl(fil_area_c)
!
      use calypso_mpi
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(filter_3d_area_ctl), intent(inout) :: fil_area_c
!
!
      call bcast_ctl_array_c1(fil_area_c%filter_area_ctl)
!
      call calypso_mpi_bcast_one_logical                                &
     &   (fil_area_c%flag_filter_area_ctl, 0)
      call calypso_mpi_bcast_character(fil_area_c%block_name,           &
     &                                 cast_long(kchara), 0)
!
      end subroutine bcast_filter_area_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine init_filter_area_ctl(hd_block, fil_area_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(filter_3d_area_ctl), intent(inout) :: fil_area_c
!
!
      fil_area_c%block_name = hd_block
      call init_chara_ctl_array_label(hd_filter_area,                   &
     &                                fil_area_c%filter_area_ctl)
!
      end subroutine init_filter_area_ctl
!
!   --------------------------------------------------------------------
!
      subroutine read_filter_area_ctl(hd_block, fil_area_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(filter_3d_area_ctl), intent(inout) :: fil_area_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(fil_area_c%flag_filter_area_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c1(c_buf%id_file, hd_filter_area,       &
     &                             fil_area_c%filter_area_ctl, c_buf)
      end do
      fil_area_c%flag_filter_area_ctl = .TRUE.
!
      end subroutine read_filter_area_ctl
!
!   --------------------------------------------------------------------
!
      subroutine write_filter_area_ctl(fil_area_c, c_buf)
!
      use write_control_elements
!
      type(filter_3d_area_ctl), intent(in) :: fil_area_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(fil_area_c%flag_filter_area_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       fil_area_c%block_name)
      call write_control_array_c1(c_buf%id_file, c_buf%level,           &
     &                            fil_area_c%filter_area_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      fil_area_c%block_name)
!
      end subroutine write_filter_area_ctl
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_3d_filter
