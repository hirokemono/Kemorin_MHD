!>@file   control_file_masking_IO.f90
!!        module control_file_masking_IO
!!
!!@author H. Matsui
!!@date Programmed in Dec. 2026
!!
!>@brief  control block IO selector for spherical shell sprctor monitor
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_masking(icount, hd_block,         &
!!     &                                     file_name, mask_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(masking_by_field_ctl), intent(inout), target :: mask_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_block_masking(icount, hd_block,        &
!!     &                                     file_name, mask_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!      type(masking_by_field_ctl), intent(in), target :: mask_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!
!!      begin masking_control
!!        masking_type         field or geometry
!!        masking_field        magnetic_field
!!        masking_component    magnitude
!!        array masking_range      1
!!          masking_range       0.5    0.8
!!          ...
!!        end array masking_range
!!      end masking_control
!!
!! =======================================================
!!@endverbatim
!
      module control_file_masking_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_masking
!
      implicit  none
!
      private :: read_ctl_file_masking_c
      private :: read_ctl_data_masking_c
!
      private :: set_masking_ctl_flag_c
      private :: exit_masking_ctl_flag_c
      private :: read_masking_ctl_items_c
      private :: write_masking_ctl_data_c
      private :: init_masking_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_masking(icount, hd_block,           &
     &                                     file_name, mask_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(masking_by_field_ctl), intent(inout), target :: mask_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, hd_block, file_name,       &
     &                               c_loc(mask_ctl), c_buf,            &
     &                               read_ctl_file_masking_c,           &
     &                               read_ctl_data_masking_c)
!
      end subroutine sel_read_ctl_block_masking
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_masking(icount, hd_block,          &
     &                                     file_name, mask_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(masking_by_field_ctl), intent(in), target :: mask_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, hd_block, file_name,       &
    &                                c_loc(mask_ctl), c_buf,            &
    &                                write_masking_ctl_data_c,          &
    &                                exit_masking_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_masking
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_masking_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_masking_c,                   &
     &                       init_masking_ctl_label_c,                  &
     &                       exit_masking_ctl_flag_c)
!
      end subroutine read_ctl_file_masking_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_masking_c(hd_block, blk_ptr, c_buf)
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
     &                             read_masking_ctl_items_c,            &
     &                             set_masking_ctl_flag_c,              &
     &                             exit_masking_ctl_flag_c)
!
      end subroutine read_ctl_data_masking_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_masking_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(masking_by_field_ctl), pointer :: mask_ctl
!
      call c_f_pointer(blk_ptr, mask_ctl)
      mask_ctl%flag_mask_ctl = flag
!
      end subroutine set_masking_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_masking_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(masking_by_field_ctl), pointer :: mask_ctl
!
      call c_f_pointer(blk_ptr, mask_ctl)
      exit_masking_ctl_flag_c = mask_ctl%flag_mask_ctl
!
      end function exit_masking_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_masking_ctl_items_c(blk_ptr, c_buf)
!
      use ctl_data_sph_monitor_IO
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(masking_by_field_ctl), pointer :: mask_ctl
!
      call c_f_pointer(blk_ptr, mask_ctl)
      call read_masking_ctl_items(mask_ctl, c_buf)
!
      end subroutine read_masking_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_masking_ctl_data_c(blk_ptr, c_buf)
!
      use ctl_data_sph_monitor_IO
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(masking_by_field_ctl), pointer :: mask_ctl
!
      call c_f_pointer(blk_ptr, mask_ctl)
      call write_masking_ctl_data(mask_ctl, c_buf)
!
      end subroutine write_masking_ctl_data_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_masking_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_sph_monitor_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(masking_by_field_ctl), pointer :: mask_ctl
!
      call c_f_pointer(blk_ptr, mask_ctl)
      call init_masking_ctl_label(hd_block, mask_ctl)
!
      end subroutine init_masking_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module control_file_masking_IO
