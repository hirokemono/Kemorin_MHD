!>@file   ctl_file_mid_equator_IO.f90
!!        module ctl_file_mid_equator_IO
!!
!!@author H. Matsui
!!@date Programmed in Dec., 2026
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_mid_equator(icount, hd_block,      &
!!     &                                     file_name, meq_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(mid_equator_control), intent(inout), target :: meq_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_file_mid_equator(icount, hd_block,     &
!!     &                                     file_name, meq_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(mid_equator_control), intent(inout), target :: meq_ctl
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
      module ctl_file_mid_equator_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_mid_equator
!
      implicit  none
!
      private :: read_ctl_file_mid_equator_c
      private :: read_ctl_data_mid_equator_c
!
      private :: set_mid_eq_monitor_ctl_flag_c
      private :: exit_mid_eq_monitor_ctl_flag_c
      private :: read_mid_eq_monitor_ctl_item_c
      private :: write_mid_eq_monitor_ctl_c
      private :: init_mid_eq_mntr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_mid_equator(icount, hd_block,        &
     &                                      file_name, meq_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(mid_equator_control), intent(inout), target :: meq_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, hd_block, file_name,       &
     &                               c_loc(meq_ctl), c_buf,             &
     &                               read_ctl_file_mid_equator_c,       &
     &                               read_ctl_data_mid_equator_c)
!
      end subroutine sel_read_ctl_file_mid_equator
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_mid_equator(icount, hd_block,       &
     &                                      file_name, meq_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(mid_equator_control), intent(in), target :: meq_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, hd_block, file_name,       &
    &                                c_loc(meq_ctl), c_buf,             &
    &                                write_mid_eq_monitor_ctl_c,        &
    &                                exit_mid_eq_monitor_ctl_flag_c)
!
      end subroutine sel_write_ctl_file_mid_equator
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_mid_equator_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_mid_equator_c,               &
     &                       init_mid_eq_mntr_ctl_label_c,              &
     &                       exit_mid_eq_monitor_ctl_flag_c)
!
      end subroutine read_ctl_file_mid_equator_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_mid_equator_c(hd_block, blk_ptr, c_buf)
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
     &                             read_mid_eq_monitor_ctl_item_c,      &
     &                             set_mid_eq_monitor_ctl_flag_c,       &
     &                             exit_mid_eq_monitor_ctl_flag_c)
!
      end subroutine read_ctl_data_mid_equator_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_mid_eq_monitor_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_control), pointer :: meq_ctl
!
      call c_f_pointer(blk_ptr, meq_ctl)
      meq_ctl%flag_mid_eq_minitor_ctl = flag
!
      end subroutine set_mid_eq_monitor_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_mid_eq_monitor_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(mid_equator_control), pointer :: meq_ctl
!
      call c_f_pointer(blk_ptr, meq_ctl)
      exit_mid_eq_monitor_ctl_flag_c = meq_ctl%flag_mid_eq_minitor_ctl
!
      end function exit_mid_eq_monitor_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_mid_eq_monitor_ctl_item_c(blk_ptr, c_buf)
!
      use t_ctl_data_mid_equator
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_control), pointer :: meq_ctl
!
      call c_f_pointer(blk_ptr, meq_ctl)
      call read_mid_eq_monitor_ctl_item(meq_ctl, c_buf)
!
      end subroutine read_mid_eq_monitor_ctl_item_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_mid_eq_monitor_ctl_c(blk_ptr, c_buf)
!
      use t_ctl_data_mid_equator
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_control), pointer :: meq_ctl
!
      call c_f_pointer(blk_ptr, meq_ctl)
      call write_mid_eq_monitor_ctl(meq_ctl, c_buf)
!
      end subroutine write_mid_eq_monitor_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_mid_eq_mntr_ctl_label_c(hd_block, blk_ptr)
!
      use t_ctl_data_mid_equator
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_control), pointer :: meq_ctl
!
      call c_f_pointer(blk_ptr, meq_ctl)
      call init_mid_eq_monitor_ctl_label(hd_block, meq_ctl)
!
      end subroutine init_mid_eq_mntr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_mid_equator_IO
