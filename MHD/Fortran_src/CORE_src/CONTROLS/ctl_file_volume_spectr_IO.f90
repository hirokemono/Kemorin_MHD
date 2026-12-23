!>@file   ctl_file_volume_spectr_IO.f90
!!        module ctl_file_volume_spectr_IO
!!
!!@author H. Matsui
!!@date Programmed in Dec., 2026
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_vol_spectr(icount, hd_block,       &
!!     &                                        file_name, v_pwr, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(volume_spectr_control), intent(inout), target :: v_pwr
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_file_vol_spectr(icount, hd_block,      &
!!     &                                         file_name, v_pwr, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(volume_spectr_control), intent(inout), target :: v_pwr
!!        type(buffer_for_control), intent(inout)  :: c_buf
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
      module ctl_file_volume_spectr_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_sph_vol_spectr
!
      implicit  none
!
      private :: read_ctl_file_vol_spectr_c
      private :: read_ctl_data_vol_spectr_c
!
      private :: set_volume_spectr_ctl_flag_c
      private :: exit_volume_spectr_ctl_flag_c
      private :: read_volume_spectr_ctl_items_c
      private :: write_volume_spectr_ctl_data_c
      private :: init_each_vol_spectr_labels_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_vol_spectr(icount, hd_block,         &
     &                                        file_name, v_pwr, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(volume_spectr_control), intent(inout), target :: v_pwr
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, hd_block, file_name,       &
     &                               c_loc(v_pwr), c_buf,               &
     &                               read_ctl_file_vol_spectr_c,        &
     &                               read_ctl_data_vol_spectr_c)
!
      end subroutine sel_read_ctl_file_vol_spectr
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_vol_spectr(icount, hd_block,        &
     &                                         file_name, v_pwr, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(volume_spectr_control), intent(in), target :: v_pwr
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, hd_block, file_name,       &
    &                                c_loc(v_pwr), c_buf,               &
    &                                write_volume_spectr_ctl_data_c,    &
    &                                exit_volume_spectr_ctl_flag_c)
!
      end subroutine sel_write_ctl_file_vol_spectr
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_vol_spectr_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_vol_spectr_c,                &
     &                       init_each_vol_spectr_labels_c,             &
     &                       exit_volume_spectr_ctl_flag_c)
!
      end subroutine read_ctl_file_vol_spectr_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_vol_spectr_c(hd_block, blk_ptr, c_buf)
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
     &                             read_volume_spectr_ctl_items_c,      &
     &                             set_volume_spectr_ctl_flag_c,        &
     &                             exit_volume_spectr_ctl_flag_c)
!
      end subroutine read_ctl_data_vol_spectr_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_volume_spectr_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(volume_spectr_control), pointer :: v_pwr
!
      call c_f_pointer(blk_ptr, v_pwr)
      v_pwr%flag_vol_spectr_ctl = flag
!
      end subroutine set_volume_spectr_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_volume_spectr_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(volume_spectr_control), pointer :: v_pwr
!
      call c_f_pointer(blk_ptr, v_pwr)
      exit_volume_spectr_ctl_flag_c = v_pwr%flag_vol_spectr_ctl
!
      end function exit_volume_spectr_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_volume_spectr_ctl_items_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(volume_spectr_control), pointer :: v_pwr
!
      call c_f_pointer(blk_ptr, v_pwr)
      call read_volume_spectr_ctl_items(v_pwr, c_buf)
!
      end subroutine read_volume_spectr_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_volume_spectr_ctl_data_c(blk_ptr, c_buf)
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(volume_spectr_control), pointer :: v_pwr
!
      call c_f_pointer(blk_ptr, v_pwr)
      call write_each_vol_spectr_ctl(v_pwr, c_buf)
!
      end subroutine write_volume_spectr_ctl_data_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_each_vol_spectr_labels_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(volume_spectr_control), pointer :: v_pwr
!
      call c_f_pointer(blk_ptr, v_pwr)
      call init_each_vol_spectr_labels(hd_block, v_pwr)
!
      end subroutine init_each_vol_spectr_labels_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_volume_spectr_IO
