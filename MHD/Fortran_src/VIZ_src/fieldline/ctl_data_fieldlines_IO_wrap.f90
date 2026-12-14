!>@file   ctl_data_fieldlines_IO_wrap.f90
!!        module ctl_data_fieldlines_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for repartition for visuzlization
!!
!!@verbatim
!!      subroutine sel_read_ctl_fieldline(icount, id_control, hd_block, &
!!     &                                 file_name, fline_c,            &
!!     &                                 c_buf, error_file)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(fline_ctl), intent(inout), target :: fline_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!      subroutine read_ctl_file_fieldline(id_control, file_name,       &
!!     &                                   hd_block, fline_c, c_buf)
!!      subroutine read_ctl_block_fieldline(id_control, hd_block,       &
!!     &                                    fline_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(fline_ctl), intent(inout) :: fline_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_fieldline(icount, id_control, hd_block,&
!!     &                                   file_name, fline_c, c_buf)
!!      subroutine write_ctl_file_fieldline(id_control, file_name,      &
!!     &                                    fline_c)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(fline_ctl), intent(inout), target :: fline_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!    array  fieldline
!!      file  fieldline  'ctl_fline_magne'
!!    end array fieldline
!! =======================================================
!!@endverbatim
!
      module ctl_data_fieldlines_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_flines
!
      implicit  none
!
      private :: set_fieldline_ctl_flag_c
      private :: exit_fieldline_ctl_flag_c
      private :: read_field_line_ctl_items_c
      private :: write_field_line_ctl_c
      private :: init_field_line_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_fieldline(icount, id_control, hd_block,   &
     &                                  file_name, fline_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(fline_ctl), intent(inout), target :: fline_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block_o(icount, id_control,                &
     &                               hd_block, file_name,               &
     &                               c_loc(fline_c), c_buf,             &
     &                               read_field_line_ctl_items_c,       &
     &                               init_field_line_ctl_label_c,       &
     &                               set_fieldline_ctl_flag_c,          &
     &                               exit_fieldline_ctl_flag_c)
!
      end subroutine sel_read_ctl_fieldline
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_fieldline(id_control, file_name,         &
     &                                   hd_block, fline_c, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(fline_ctl), intent(inout), target :: fline_c
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call read_control_file_o(id_control, file_name,                     &
     &                       hd_block, c_loc(fline_c), c_buf,           &
     &                       read_field_line_ctl_items_c,               &
     &                       init_field_line_ctl_label_c,               &
     &                       set_fieldline_ctl_flag_c,                  &
     &                       exit_fieldline_ctl_flag_c)
!
      end subroutine read_ctl_file_fieldline
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_fieldline(id_control, hd_block,         &
     &                                    fline_c, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(fline_ctl), intent(inout), target :: fline_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(id_control, hd_block,                &
     &                             c_loc(fline_c), c_buf,               &
     &                             read_field_line_ctl_items_c,         &
     &                             set_fieldline_ctl_flag_c,            &
     &                             exit_fieldline_ctl_flag_c)
!
      end subroutine read_ctl_block_fieldline
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_fieldline(icount, id_control, hd_block,  &
     &                                   file_name, fline_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(fline_ctl), intent(in), target :: fline_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, id_control, hd_block,      &
    &                                file_name, c_loc(fline_c), c_buf,  &
    &                                write_field_line_ctl_c,            &
    &                                exit_fieldline_ctl_flag_c)
!
      end subroutine sel_write_ctl_fieldline
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_fieldline(id_control, file_name,        &
     &                                    fline_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(fline_ctl), intent(in), target :: fline_c
!
!
      call write_control_file(id_control, file_name,                    &
     &                        c_loc(fline_c), write_field_line_ctl_c)
!
      end subroutine write_ctl_file_fieldline
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_fieldline_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(fline_ctl), pointer :: fline_c
!
      call c_f_pointer(blk_ptr, fline_c)
      fline_c%flag_fline_ctl = flag
!
      end subroutine set_fieldline_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_fieldline_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(fline_ctl), pointer :: fline_c
!
      call c_f_pointer(blk_ptr, fline_c)
      exit_fieldline_ctl_flag_c = fline_c%flag_fline_ctl
!
      end function exit_fieldline_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_field_line_ctl_items_c(id_control,                &
     &                                       blk_ptr, c_buf)
!
      use ctl_data_field_line_IO
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(fline_ctl), pointer :: fline_c
!
      call c_f_pointer(blk_ptr, fline_c)
      call read_field_line_ctl_items(id_control, fline_c, c_buf)
!
      end subroutine read_field_line_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_field_line_ctl_c(id_control, blk_ptr, c_buf)
!
      use ctl_data_field_line_IO
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(fline_ctl), pointer :: fline_c
!
      call c_f_pointer(blk_ptr, fline_c)
      call write_field_line_ctl(id_control, fline_c, c_buf%level)
!
      end subroutine write_field_line_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_field_line_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_field_line_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(fline_ctl), pointer :: fline_c
!
      call c_f_pointer(blk_ptr, fline_c)
      call init_field_line_ctl_label(hd_block, fline_c)
!
      end subroutine init_field_line_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_fieldlines_IO_wrap
