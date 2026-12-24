!>@file   control_file_pvr_tracer_IO.f90
!!        module control_file_pvr_tracer_IO
!!
!!@author H. Matsui
!!@date Programmed in Dec. 2026
!!
!>@brief  control block IO for cross sectioning
!!
!!@verbatim
!!      subroutine sel_read_pvr_tracer_ctl(icount, hd_block, file_name, &
!!     &                                   pvr_tracer_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(pvr_tracer_ctl), intent(inout), target :: pvr_tracer_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_pvr_tracer_ctl(icount, hd_block,           &
!!     &                                 file_name, pvr_tracer_c, c_buf)
!!      subroutine write_ctl_file_pvr_tracer(id_ctl, file_name,         &
!!     &                                     pvr_tracer_c)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(pvr_tracer_ctl), intent(inout), target :: pvr_tracer_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!!! example of control for Kemo's surface rendering
!!
!!
!!    begin isosurface_ctl
!!      tracer_file_prefix       tracer_out
!!
!!      tracer_increment          10
!!      rendering_radius          3.0e-3
!!
!!      color_mode_ctl      'single_color' or 'colormap'
!!      RGB_color_ctl       0.7   0.2   0.3
!!      opacity_ctl         0.9
!!    end isosurface_ctl
!!
!! =======================================================
!!@endverbatim
!
      module control_file_pvr_tracer_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_pvr_tracer
!
      implicit  none
!
      private :: read_ctl_file_tracer_c
      private :: read_ctl_data_tracer_c
!
      private :: set_pvr_tracer_ctl_flag_c
      private :: exit_pvr_tracer_ctl_flag_c
      private :: read_pvr_tracer_ctl_items_c
      private :: write_pvr_tracer_ctl_c
      private :: init_pvr_tracer_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_pvr_tracer_ctl(icount, hd_block, file_name,   &
     &                                   pvr_tracer_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout), target :: file_name
      type(pvr_tracer_ctl), intent(inout), target :: pvr_tracer_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, hd_block, file_name,       &
     &                               c_loc(pvr_tracer_c), c_buf,        &
     &                               read_ctl_file_tracer_c,            &
     &                               read_ctl_data_tracer_c)
!
      end subroutine sel_read_pvr_tracer_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_pvr_tracer_ctl(icount, hd_block,             &
     &                                 file_name, pvr_tracer_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(pvr_tracer_ctl), intent(in), target :: pvr_tracer_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_write_control_block(icount, hd_block, file_name,      &
     &                                c_loc(pvr_tracer_c), c_buf,       &
     &                                write_pvr_tracer_ctl_c,           &
     &                                exit_pvr_tracer_ctl_flag_c)
!
      end subroutine sel_write_pvr_tracer_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_tracer_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_tracer_c,                    &
     &                       init_pvr_tracer_ctl_label_c,               &
     &                       exit_pvr_tracer_ctl_flag_c)
!
      end subroutine read_ctl_file_tracer_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_tracer_c(hd_block, blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(hd_block, blk_ptr, c_buf,            &
     &                             read_pvr_tracer_ctl_items_c,         &
     &                             set_pvr_tracer_ctl_flag_c,           &
     &                             exit_pvr_tracer_ctl_flag_c)
!
      end subroutine read_ctl_data_tracer_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_pvr_tracer(id_ctl, file_name,           &
     &                                     pvr_tracer_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      type(pvr_tracer_ctl), intent(in), target :: pvr_tracer_c
!
      type(buffer_for_control) :: new_cbuf
!
      call init_buffer_for_control(id_ctl, file_name, izero, new_cbuf)
      call write_control_file(c_loc(pvr_tracer_c), new_cbuf,            &
     &                        write_pvr_tracer_ctl_c)
!
      end subroutine write_ctl_file_pvr_tracer
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_tracer_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_tracer_ctl), pointer :: pvr_tracer_c
!
      call c_f_pointer(blk_ptr, pvr_tracer_c)
      pvr_tracer_c%flag_pvr_tracer_ctl = flag
!
      end subroutine set_pvr_tracer_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_tracer_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_tracer_ctl), pointer :: pvr_tracer_c
!
      call c_f_pointer(blk_ptr, pvr_tracer_c)
      exit_pvr_tracer_ctl_flag_c = pvr_tracer_c%flag_pvr_tracer_ctl
!
      end function exit_pvr_tracer_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_tracer_ctl_items_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_tracer_ctl), pointer :: pvr_tracer_c
!
      call c_f_pointer(blk_ptr, pvr_tracer_c)
      call read_pvr_tracer_ctl_items(pvr_tracer_c, c_buf)
!
      end subroutine read_pvr_tracer_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_tracer_ctl_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_tracer_ctl), pointer :: pvr_tracer_c
!
      call c_f_pointer(blk_ptr, pvr_tracer_c)
      call write_pvr_tracer_ctl(pvr_tracer_c, c_buf)
!
      end subroutine write_pvr_tracer_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_tracer_ctl_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_tracer_ctl), pointer :: pvr_tracer_c
!
      call c_f_pointer(blk_ptr, pvr_tracer_c)
      call init_pvr_tracer_ctl_label(hd_block, pvr_tracer_c)
!
      end subroutine init_pvr_tracer_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module control_file_pvr_tracer_IO
