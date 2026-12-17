!>@file   ctl_file_each_pvr_IO.f90
!!@brief  module ctl_file_each_pvr_IO
!!
!!@date  Programmed by H.Matsui in May. 2006
!
!>@brief Set PVR parameters from control files
!!
!!@verbatim
!!      subroutine sel_read_control_pvr(id_control, hd_pvr_ctl,         &
!!     &          icount, fname_pvr_ctl, pvr_ctl_type, c_buf)
!!      subroutine read_control_pvr_file(id_control, fname_pvr_ctl,     &
!!     &          hd_pvr_ctl, pvr_ctl_type, c_buf, error_file)
!!      subroutine read_control_pvr_update(id_control, fname_pvr_ctl,   &
!!     &                                   hd_pvr_ctl, pvr_ctl_type)
!!        integer(kind = kint), intent(in) :: id_control
!!        integer(kind = kint), intent(in) :: icount
!!        character(len = kchara), intent(in) :: hd_pvr_ctl
!!        character(len = kchara), intent(inout) :: fname_pvr_ctl
!!        type(pvr_parameter_ctl), intent(inout) :: pvr_ctl_type
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine sel_write_control_pvr(id_control, hd_pvr_ctl,        &
!!     &          fname_pvr_ctl, pvr_ctl_type, c_buf)
!!      subroutine write_control_pvr_file(id_control, fname_pvr_ctl,    &
!!     &                                  hd_pvr_ctl, pvr_ctl_type)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: fname_pvr_ctl
!!        character(len = kchara), intent(in) :: hd_pvr_ctl
!!        type(pvr_parameter_ctl), intent(in) :: pvr_ctl_type
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module ctl_file_each_pvr_IO
!
      use m_precision
!
      use t_control_data_4_pvr
!
      implicit none
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_pvr_update(id_control, fname_pvr_ctl,     &
     &                                   hd_pvr_ctl, pvr_ctl_type)
!
      use ctl_data_each_pvr_IO
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in)  :: fname_pvr_ctl
      character(len = kchara), intent(in)  :: hd_pvr_ctl
      type(pvr_parameter_ctl), intent(inout) :: pvr_ctl_type
!
      type(buffer_for_control) :: c_buf1
!
      call init_buffer_for_control(id_control, fname_pvr_ctl,           &
     &                             izero, c_buf1)
      if(no_file_flag(c_buf1%file_name)) return
!
      c_buf1%level = 0
      open(c_buf1%id_file, file=c_buf1%file_name, status='old')
      pvr_ctl_type%flag_pvr_ctl = .FALSE.
!
      do
        call load_one_line_from_control(c_buf1%id_file,                 &
     &                                  hd_pvr_ctl, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_pvr_update_flag(c_buf1%id_file, hd_pvr_ctl,           &
     &                            pvr_ctl_type, c_buf1)
        if(pvr_ctl_type%flag_pvr_ctl) exit
      end do
      close(c_buf1%id_file)
      if(c_buf1%iend .gt. 0) pvr_ctl_type%flag_pvr_ctl = .FALSE.
!
      end subroutine read_control_pvr_update
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_each_pvr_IO
