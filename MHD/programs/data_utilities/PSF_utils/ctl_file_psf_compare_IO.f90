!>@file   ctl_file_psf_compare_IO.f90
!!        module ctl_file_psf_compare_IO
!!
!!@author H. Matsui
!!@date Programmed in Dec., 2026
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_psf_compare(icount, hd_block,      &
!!     &                                         file_name, psf_cmp_c,  &
!!     &                                         c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(psf_compare_control), intent(inout), target :: psf_cmp_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!! -----------------------------------------------------------------
!!
!!      control block for pickup spherical harmonics
!!
!!  begin fields_on_circle_ctl
!!    field_on_circle_prefix         'monitor/dbench_field'
!!    spectr_on_circle_prefix        'monitor/dbench_spectr'
!!    field_on_circle_format         'gzip'
!!
!!    pick_circle_coord_ctl         spherical
!!    nphi_mid_eq_ctl               500
!!    pick_cylindrical_radius_ctl   0.75
!!    pick_vertical_position_ctl    0.6
!!  end fields_on_circle_ctl
!!
!! -----------------------------------------------------------------
!!@endverbatim
!
      module ctl_file_psf_compare_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_psf_compare
!
      implicit  none
!
      private :: read_ctl_file_psf_compare_c
      private :: read_ctl_data_psf_compare_c
!
      private :: set_psf_compare_ctl_flag_c
      private :: exit_psf_compare_ctl_flag_c
      private :: read_ctl_data_psf_cmp_item_c
      private :: init_ctl_data_psf_compare_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_psf_compare(icount, hd_block,        &
     &                                         file_name, psf_cmp_c,    &
     &                                         c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(psf_compare_control), intent(inout), target :: psf_cmp_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, hd_block, file_name,       &
     &                               c_loc(psf_cmp_c), c_buf,           &
     &                               read_ctl_file_psf_compare_c,       &
     &                               read_ctl_data_psf_compare_c)
!
      end subroutine sel_read_ctl_file_psf_compare
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_psf_compare_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_psf_compare_c,               &
     &                       init_ctl_data_psf_compare_c,               &
     &                       exit_psf_compare_ctl_flag_c)
!
      end subroutine read_ctl_file_psf_compare_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_psf_compare_c(hd_block, blk_ptr, c_buf)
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
     &                             read_ctl_data_psf_cmp_item_c,        &
     &                             set_psf_compare_ctl_flag_c,          &
     &                             exit_psf_compare_ctl_flag_c)
!
      end subroutine read_ctl_data_psf_compare_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_psf_compare_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_control), pointer :: psf_cmp_c
!
      call c_f_pointer(blk_ptr, psf_cmp_c)
      psf_cmp_c%flag_psf_compare_control = flag
!
      end subroutine set_psf_compare_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_psf_compare_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(psf_compare_control), pointer :: psf_cmp_c
!
      call c_f_pointer(blk_ptr, psf_cmp_c)
      exit_psf_compare_ctl_flag_c = psf_cmp_c%flag_psf_compare_control
!
      end function exit_psf_compare_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_psf_cmp_item_c(blk_ptr, c_buf)
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(psf_compare_control), pointer :: psf_cmp_c
!
      call c_f_pointer(blk_ptr, psf_cmp_c)
      call read_ctl_data_psf_compare_item(psf_cmp_c, c_buf)
!
      end subroutine read_ctl_data_psf_cmp_item_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_ctl_data_psf_compare_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_control), pointer :: psf_cmp_c
!
      call c_f_pointer(blk_ptr, psf_cmp_c)
      call init_ctl_data_psf_compare(hd_block, psf_cmp_c)
!
      end subroutine init_ctl_data_psf_compare_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_psf_compare_IO
