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
      subroutine sel_read_control_pvr(id_control, hd_pvr_ctl,           &
     &          icount, fname_pvr_ctl, pvr_ctl_type, c_buf)
!
      use ctl_data_each_pvr_IO
      use write_control_elements
!
      integer(kind = kint), intent(in) :: id_control
      integer(kind = kint), intent(in) :: icount
      character(len = kchara), intent(in) :: hd_pvr_ctl
!
      character(len = kchara), intent(inout) :: fname_pvr_ctl
      type(pvr_parameter_ctl), intent(inout) :: pvr_ctl_type
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_file_flag(c_buf, hd_pvr_ctl)) then
        fname_pvr_ctl = third_word(c_buf)
!
        call write_read_ctl_file_message                                &
     &                                (hd_pvr_ctl, icount, c_buf%level, &
     &                                fname_pvr_ctl, c_buf%error_file)
        if(c_buf%error_file) return
        call read_control_pvr_file(id_control+2, fname_pvr_ctl,         &
     &      hd_pvr_ctl, pvr_ctl_type, c_buf)
        if(c_buf%error_file) return
      else if(check_begin_flag(c_buf, hd_pvr_ctl)) then
        fname_pvr_ctl = 'NO_FILE'
!
        call write_included_message(hd_pvr_ctl, icount, c_buf%level)
        call read_pvr_ctl(id_control, hd_pvr_ctl, pvr_ctl_type, c_buf)
        if(c_buf%error_file) return
      end if
!
      end subroutine sel_read_control_pvr
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_pvr_file(id_control, fname_pvr_ctl,       &
     &          hd_pvr_ctl, pvr_ctl_type, c_buf)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: fname_pvr_ctl
      character(len = kchara), intent(in) :: hd_pvr_ctl
      type(pvr_parameter_ctl), intent(inout) :: pvr_ctl_type
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      c_buf%level = c_buf%level + 1
      open(id_control, file=fname_pvr_ctl, status='old')
      do
        call load_one_line_from_control(id_control, hd_pvr_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_pvr_ctl(id_control, hd_pvr_ctl, pvr_ctl_type, c_buf)
        if(c_buf%error_file) return
        if(pvr_ctl_type%i_pvr_ctl .gt. 0) exit
      end do
      close(id_control)
!
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_pvr_file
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
      pvr_ctl_type%i_pvr_ctl = 0
!
      do
        call load_one_line_from_control(c_buf1%id_file,                 &
     &                                  hd_pvr_ctl, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_pvr_update_flag(c_buf1%id_file, hd_pvr_ctl,           &
     &                            pvr_ctl_type, c_buf1)
        if(pvr_ctl_type%i_pvr_ctl .gt. 0) exit
      end do
      close(c_buf1%id_file)
      if(c_buf1%iend .gt. 0) pvr_ctl_type%i_pvr_ctl = - c_buf1%iend
!
      end subroutine read_control_pvr_update
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_control_pvr(id_control, hd_pvr_ctl,          &
     &          fname_pvr_ctl, pvr_ctl_type, c_buf)
!
      use ctl_data_each_pvr_IO
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: fname_pvr_ctl
      character(len = kchara), intent(in) :: hd_pvr_ctl
      type(pvr_parameter_ctl), intent(in) :: pvr_ctl_type
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(no_file_flag(fname_pvr_ctl)) then
        write(*,'(a)') ' is included.'
        call write_pvr_ctl(id_control, hd_pvr_ctl, pvr_ctl_type, c_buf)
      else if(id_control .eq. id_monitor) then
        write(*,'(2a)') ' should be written to file ... ',              &
     &                trim(fname_pvr_ctl)
        call write_pvr_ctl(id_control, hd_pvr_ctl, pvr_ctl_type, c_buf)
      else
        write(*,'(2a)') ' is written to file...', trim(fname_pvr_ctl)
        call write_file_name_for_ctl_line(id_control, c_buf%level,      &
     &                                    hd_pvr_ctl, fname_pvr_ctl)
        call write_control_pvr_file(id_control+2, fname_pvr_ctl,        &
     &                              hd_pvr_ctl,  pvr_ctl_type)
      end if
!
      end subroutine sel_write_control_pvr
!
!  ---------------------------------------------------------------------
!
      subroutine write_control_pvr_file(id_control, fname_pvr_ctl,      &
     &                                  hd_pvr_ctl, pvr_ctl_type)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: fname_pvr_ctl
      character(len = kchara), intent(in) :: hd_pvr_ctl
      type(pvr_parameter_ctl), intent(in) :: pvr_ctl_type
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(id_control, fname_pvr_ctl,           &
     &                             izero, c_buf1)
      open(c_buf1%id_file, file=c_buf1%file_name)
      call write_pvr_ctl(c_buf1%id_file, hd_pvr_ctl,                    &
     &                   pvr_ctl_type, c_buf1)
      close(c_buf1%id_file)
!
      end subroutine write_control_pvr_file
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_each_pvr_IO
