!>@file   ctl_file_fieldlines_IO.f90
!!@brief  module ctl_file_fieldlines_IO
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for cross sections
!!
!!@verbatim
!!      subroutine read_files_4_fline_ctl(id_control, hd_block,         &
!!     &                                  fline_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(inout) :: file_name
!!        type(fieldline_controls), intent(inout) :: fline_ctls
!!        type(fline_ctl), intent(inout)  :: fline_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine write_files_4_fline_ctl(id_control, hd_block,        &
!!     &                                   fline_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: file_name
!!        character(len=kchara), intent(in) :: hd_block
!!        type(fieldline_controls), intent(in) :: fline_ctls
!!        type(fline_ctl), intent(in)  :: fline_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array  fieldline
!!      file  fieldline  'ctl_fline_magne'
!!    end array fieldline
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_file_fieldlines_IO
!
      use m_precision
      use m_constants
!
      use m_machine_parameter
      use t_ctl_data_field_line
      use t_control_data_flines
!
      implicit  none
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_files_4_fline_ctl(id_control, hd_block,           &
     &                                  fline_ctls, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
      use ctl_data_field_line_IO
      use write_control_elements
      use ctl_data_fieldlines_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(fieldline_controls), intent(inout) :: fline_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: n_append
!
      if(check_array_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(allocated(fline_ctls%fline_ctl_struct)) return
      call alloc_fline_ctl_struct(fline_ctls)
!
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_array_flag(c_buf, hd_block)) exit
!
        if(check_file_flag(c_buf, hd_block)                             &
     &        .or. check_begin_flag(c_buf, hd_block)) then
          n_append = fline_ctls%num_fline_ctl
          call append_fline_control(n_append, hd_block, fline_ctls)
!
          call sel_read_ctl_fieldline                                   &
     &       (fline_ctls%num_fline_ctl, id_control, hd_block,           &
     &        fline_ctls%fname_fline_ctl(fline_ctls%num_fline_ctl),     &
     &        fline_ctls%fline_ctl_struct(fline_ctls%num_fline_ctl),    &
     &        c_buf)
          if(c_buf%error_file) return
        end if
      end do
!
      end subroutine read_files_4_fline_ctl
!
!   --------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_files_4_fline_ctl(id_control, hd_block,          &
     &                                   fline_ctls, c_buf)
!
      use write_control_elements
      use ctl_data_fieldlines_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(fieldline_controls), intent(in) :: fline_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: i
!
      if(fline_ctls%num_fline_ctl .le. 0) return
!
      c_buf%level = write_array_flag_for_ctl(id_control,                &
     &                                       c_buf%level, hd_block)
      do i = 1, fline_ctls%num_fline_ctl
        call sel_write_ctl_fieldline(i, id_control, hd_block,           &
     &                               fline_ctls%fname_fline_ctl(i),     &
     &                               fline_ctls%fline_ctl_struct(i),    &
     &                               c_buf)
      end do
      c_buf%level = write_end_array_flag_for_ctl(id_control,            &
     &                                           c_buf%level, hd_block)
!
      end subroutine write_files_4_fline_ctl
!
!   --------------------------------------------------------------------
!
      end module ctl_file_fieldlines_IO
