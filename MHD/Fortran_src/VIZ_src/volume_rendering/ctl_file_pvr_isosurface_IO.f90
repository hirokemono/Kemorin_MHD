!>@file   ctl_file_pvr_isosurface_IO.f90
!!        module ctl_file_pvr_isosurface_IO
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for repartition for visuzlization
!!
!!@verbatim
!!      subroutine sel_read_ctl_pvr_isosurface(icount, hd_block,        &
!!     &                                       file_name, pvr_iso_ctl,  &
!!     &                                       c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(pvr_isosurf_ctl), intent(inout), target :: pvr_iso_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_pvr_isosurface(icount, hd_block,       &
!!     &                                        file_name, pvr_iso_ctl, &
!!     &                                        c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(pvr_isosurf_ctl), intent(inout), target :: pvr_iso_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!    begin isosurface_ctl
!!      isosurf_value       0.3
!!      opacity_ctl         0.9
!!      surface_direction   normal
!!    end isosurface_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_file_pvr_isosurface_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_pvr_isosurface
!
      implicit  none
!
      private :: read_ctl_block_pvr_isosurface_c
      private :: read_ctl_file_pvr_isosurface_c
!
      private :: set_pvr_isosurface_ctl_flag_c
      private :: exit_pvr_isosurface_ctl_flag_c
      private :: read_pvr_isosurf_ctl_items_c
      private :: write_pvr_isosurface_ctl_c
      private :: init_pvr_isosurface_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_pvr_isosurface(icount, hd_block,          &
     &                                       file_name, pvr_iso_ctl,    &
     &                                       c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(pvr_isosurf_ctl), intent(inout), target :: pvr_iso_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, hd_block, file_name,       &
     &                               c_loc(pvr_iso_ctl), c_buf,         &
     &                               read_ctl_file_pvr_isosurface_c,    &
     &                               read_ctl_block_pvr_isosurface_c)
!
      end subroutine sel_read_ctl_pvr_isosurface
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_pvr_isosurface(icount, hd_block,         &
     &                                        file_name, pvr_iso_ctl,   &
     &                                        c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(pvr_isosurf_ctl), intent(in), target :: pvr_iso_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, hd_block, file_name,       &
    &                                c_loc(pvr_iso_ctl), c_buf,         &
    &                                write_pvr_isosurface_ctl_c,        &
    &                                exit_pvr_isosurface_ctl_flag_c)
!
      end subroutine sel_write_ctl_pvr_isosurface
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_pvr_isosurface_c(hd_block,               &
     &                                          blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_block_pvr_isosurface_c,           &
     &                       init_pvr_isosurface_ctl_label_c,           &
     &                       exit_pvr_isosurface_ctl_flag_c)
!
      end subroutine read_ctl_file_pvr_isosurface_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_pvr_isosurface_c(hd_block,              &
     &                                           blk_ptr, c_buf)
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
     &                             read_pvr_isosurf_ctl_items_c,        &
     &                             set_pvr_isosurface_ctl_flag_c,       &
     &                             exit_pvr_isosurface_ctl_flag_c)
!
      end subroutine read_ctl_block_pvr_isosurface_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_isosurface_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurf_ctl), pointer :: pvr_iso_ctl
!
      call c_f_pointer(blk_ptr, pvr_iso_ctl)
      pvr_iso_ctl%flag_pvr_isosurf_ctl = flag
!
      end subroutine set_pvr_isosurface_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_isosurface_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_isosurf_ctl), pointer :: pvr_iso_ctl
!
      call c_f_pointer(blk_ptr, pvr_iso_ctl)
      exit_pvr_isosurface_ctl_flag_c = pvr_iso_ctl%flag_pvr_isosurf_ctl
!
      end function exit_pvr_isosurface_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_isosurf_ctl_items_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurf_ctl), pointer :: pvr_iso_ctl
!
      call c_f_pointer(blk_ptr, pvr_iso_ctl)
      call read_pvr_isosurface_ctl_items(pvr_iso_ctl, c_buf)
!
      end subroutine read_pvr_isosurf_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_isosurface_ctl_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurf_ctl), pointer :: pvr_iso_ctl
!
      call c_f_pointer(blk_ptr, pvr_iso_ctl)
      call write_pvr_isosurface_ctl(pvr_iso_ctl, c_buf)
!
      end subroutine write_pvr_isosurface_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_isosurface_ctl_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurf_ctl), pointer :: pvr_iso_ctl
!
      call c_f_pointer(blk_ptr, pvr_iso_ctl)
      call init_pvr_isosurface_ctl_label(hd_block, pvr_iso_ctl)
!
      end subroutine init_pvr_isosurface_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_pvr_isosurface_IO
