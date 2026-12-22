!>@file   ctl_block_pvr_colorbar_IO.f90
!!@brief  module ctl_block_pvr_colorbar_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_pvr_colorbar_ctl(hd_block, cbar_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_colorbar_ctl), intent(inout), target :: cbar_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_pvr_colorbar_ctl(cbar_ctl, c_buf)
!!        type(pvr_colorbar_ctl), intent(in) :: cbar_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!     example of color control for Kemo's volume rendering
!!
!!begin volume_rendering   (BMP or PNG)
!!  begin colorbar_ctl
!!    colorbar_switch_ctl    ON
!!    colorbar_scale_ctl     ON
!!    colorbar_position_ctl  'side' or 'bottom'
!!    zeromarker_switch      ON
!!    colorbar_range     0.0   1.0
!!    font_size_ctl         3
!!    num_grid_ctl     4
!!!
!!    axis_label_switch      ON
!!    time_label_switch      ON
!!    map_grid_switch        ON
!!  end colorbar_ctl
!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
      module ctl_block_pvr_colorbar_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_pvr_colorbar
!
      implicit  none
!
      private :: read_pvr_colorbar_ctl_items_c
      private :: set_pvr_colorbar_ctl_flag_c
      private :: exit_pvr_colorbar_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_pvr_colorbar_ctl(hd_block, cbar_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(pvr_colorbar_ctl), intent(inout), target :: cbar_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(cbar_ctl), c_buf,    &
     &                             read_pvr_colorbar_ctl_items_c,       &
     &                             set_pvr_colorbar_ctl_flag_c,         &
     &                             exit_pvr_colorbar_ctl_flag_c)
!
      end subroutine read_pvr_colorbar_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_colorbar_ctl(cbar_ctl, c_buf)
!
      use write_control_elements
      use ctl_data_pvr_colorbar_IO
!
      type(pvr_colorbar_ctl), intent(in) :: cbar_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(cbar_ctl%flag_pvr_colorbar .eqv. .FALSE.) return
!
      maxlen = max_label_pvr_colorbar_ctl(izero)
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       cbar_ctl%block_name)
      call write_pvr_colorbar_ctl_items(maxlen, cbar_ctl, c_buf)
      c_buf%level = write_end_flag_for_ctl(c_buf%id_file, c_buf%level,  &
     &                                     cbar_ctl%block_name)
!
      end subroutine write_pvr_colorbar_ctl
!
!   --------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_colorbar_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_colorbar_ctl), pointer :: cbar_ctl
!
      call c_f_pointer(blk_ptr, cbar_ctl)
      cbar_ctl%flag_pvr_colorbar = flag
!
      end subroutine set_pvr_colorbar_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_colorbar_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_colorbar_ctl), pointer :: cbar_ctl
!
      call c_f_pointer(blk_ptr, cbar_ctl)
      exit_pvr_colorbar_ctl_flag_c = cbar_ctl%flag_pvr_colorbar
!
      end function exit_pvr_colorbar_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_colorbar_ctl_items_c(blk_ptr, c_buf)
!
      use ctl_data_pvr_colorbar_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(pvr_colorbar_ctl), pointer :: cbar_ctl
!
      call c_f_pointer(blk_ptr, cbar_ctl)
      call read_pvr_colorbar_ctl_items(cbar_ctl, c_buf)
!
      end subroutine read_pvr_colorbar_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_pvr_colorbar_IO
