!>@file   ctl_file_SGS_filter_IO.f90
!!        module ctl_file_SGS_filter_IO
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control data IO for field list for visualizer
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_SGS_filter(icount, hd_block,      &
!!     &                                     file_name, sphf_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(sph_filter_ctl_type), intent(inout), target :: sphf_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_block_SGS_filter(icount, hd_block,     &
!!     &                                     file_name, sphf_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(sph_filter_ctl_type), intent(inout), target :: sphf_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!        begin sph_filter_ctl
!!          sph_filter_type      'gaussian'
!!!          sph_filter_type      'cutoff'
!!          radial_filter_type   'gaussian'
!!          number_of_moments
!!          radial_filter_width     1.0
!!          sphere_filter_width     1.0
!!        end   sph_filter_ctl
!!        begin sph_filter_ctl
!!          sph_filter_type      'recursive'
!!          radial_filter_type   'recursive'
!!          number_of_moments
!!          radial_filter_width     2.0
!!          sphere_filter_width     2.0
!!          sphere_filter_width     2.0
!!          first_reference_filter_ID    1
!!          second_reference_filter_ID   1
!!        end   sph_filter_ctl
!! =======================================================
!!@endverbatim
!
      module ctl_file_SGS_filter_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_SGS_filter
!
      implicit  none
!
      private :: read_ctl_file_SGS_filter_c
      private :: read_ctl_block_SGS_filter_c
!
      private :: set_sph_filter_ctl_flag_c
      private :: exit_sph_filter_ctl_flag_c
      private :: read_ctl_data_SGS_filter_c
      private :: write_ctl_data_SGS_filter_c
      private :: init_ctl_SGS_filter_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_SGS_filter(icount, hd_block,        &
     &                                     file_name, sphf_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(sph_filter_ctl_type), intent(inout), target :: sphf_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, hd_block, file_name,       &
     &                               c_loc(sphf_ctl), c_buf,            &
     &                               read_ctl_file_SGS_filter_c,        &
     &                               read_ctl_block_SGS_filter_c)
!
      end subroutine sel_read_ctl_block_SGS_filter
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_SGS_filter(icount, hd_block,       &
     &                                     file_name, sphf_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(sph_filter_ctl_type), intent(in), target :: sphf_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, hd_block, file_name,       &
    &                                c_loc(sphf_ctl), c_buf,            &
    &                                write_ctl_data_SGS_filter_c,       &
    &                                exit_sph_filter_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_SGS_filter
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_SGS_filter_c(hd_block, blk_ptr, c_buf)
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
     &                       read_ctl_block_SGS_filter_c,               &
     &                       init_ctl_SGS_filter_label_c,               &
     &                       exit_sph_filter_ctl_flag_c)
!
      end subroutine read_ctl_file_SGS_filter_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_SGS_filter_c(hd_block, blk_ptr, c_buf)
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
     &                             read_ctl_data_SGS_filter_c,          &
     &                             set_sph_filter_ctl_flag_c,           &
     &                             exit_sph_filter_ctl_flag_c)
!
      end subroutine read_ctl_block_SGS_filter_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_sph_filter_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_ctl_type), pointer :: sphf_ctl
!
      call c_f_pointer(blk_ptr, sphf_ctl)
      sphf_ctl%flag_sph_filter_ctl = flag
!
      end subroutine set_sph_filter_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_sph_filter_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(sph_filter_ctl_type), pointer :: sphf_ctl
!
      call c_f_pointer(blk_ptr, sphf_ctl)
      exit_sph_filter_ctl_flag_c = sphf_ctl%flag_sph_filter_ctl
!
      end function exit_sph_filter_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_SGS_filter_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_ctl_type), pointer :: sphf_ctl
!
      call c_f_pointer(blk_ptr, sphf_ctl)
      call read_control_items_SGS_filter(sphf_ctl, c_buf)
!
      end subroutine read_ctl_data_SGS_filter_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_data_SGS_filter_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_ctl_type), pointer :: sphf_ctl
!
      call c_f_pointer(blk_ptr, sphf_ctl)
      call write_control_4_SGS_filter(sphf_ctl, c_buf)
!
      end subroutine write_ctl_data_SGS_filter_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_ctl_SGS_filter_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_ctl_type), pointer :: sphf_ctl
!
      call c_f_pointer(blk_ptr, sphf_ctl)
      call init_control_SGS_filter_label(hd_block, sphf_ctl)
!
      end subroutine init_ctl_SGS_filter_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_SGS_filter_IO
