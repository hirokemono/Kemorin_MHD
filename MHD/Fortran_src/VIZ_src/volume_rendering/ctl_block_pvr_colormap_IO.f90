!>@file   ctl_block_pvr_colormap_IO.f90
!!@brief  module ctl_block_pvr_colormap_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_pvr_colordef_ctl(hd_block, color_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_colormap_ctl), intent(inout), target :: color_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_pvr_colordef_ctl(color, level)
!!        type(pvr_colormap_ctl), intent(in) :: color
!!        integer(kind = kint), intent(inout) :: level
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!     example of color control for Kemo's volume rendering
!!
!!  begin colormap_ctl
!!    colormap_mode_ctl       rainbow
!!    background_color_ctl    0.0   0.0   0.0
!!!
!!    LIC_color_field             magnetic_field
!!    LIC_color_componenet        magnitude
!!
!!    LIC_transparent_field         magnetic_field
!!    LIC_transparent_componenet    magnitude
!!!
!!    data_mapping_ctl   Colormap_list
!!    array color_table_ctl    3
!!      color_table_ctl    0.0   0.0
!!      color_table_ctl    0.5   0.5
!!      color_table_ctl    1.0   1.0
!!    end array color_table_ctl
!!!
!!    opacity_style_ctl              point_linear
!!    array  linear_opacity_ctl         7
!!      linear_opacity_ctl   0.0     0.01
!!      linear_opacity_ctl   0.01    0.015
!!      linear_opacity_ctl   0.2     0.02
!!      linear_opacity_ctl   0.6     0.04
!!      linear_opacity_ctl   0.7     0.03
!!      linear_opacity_ctl   0.85    0.01
!!      linear_opacity_ctl   0.95    0.001
!!    end array linear_opacity_ctl
!!    constant_opacity_ctl           0.003
!!!
!!    range_min_ctl   0.0
!!    range_max_ctl   1.0
!!  end colormap_ctl
!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
      module ctl_block_pvr_colormap_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_pvr_colormap
!
      implicit  none
!
      private :: read_pvr_colordef_ctl_items_c
      private :: set_pvr_colordef_ctl_flag_c
      private :: exit_pvr_colordef_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_pvr_colordef_ctl(hd_block, color_c, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(pvr_colormap_ctl), intent(inout), target :: color_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(color_c), c_buf,     &
     &                             read_pvr_colordef_ctl_items_c,       &
     &                             set_pvr_colordef_ctl_flag_c,         &
     &                             exit_pvr_colordef_ctl_flag_c)
!
      end subroutine read_pvr_colordef_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_colordef_ctl(color, c_buf)
!
      use write_control_elements
      use ctl_data_pvr_colormap_IO
!
      type(pvr_colormap_ctl), intent(in) :: color
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(color%flag_pvr_colordef .eqv. .FALSE.) return
!
      maxlen = max_label_pvr_colormap_ctl(izero)
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       color%block_name)
      call write_pvr_colordef_ctl_items(maxlen, color, c_buf)
      c_buf%level = write_end_flag_for_ctl(c_buf%id_file, c_buf%level,  &
     &                                     color%block_name)
!
      end subroutine write_pvr_colordef_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_colordef_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_colormap_ctl), pointer :: color_c
!
      call c_f_pointer(blk_ptr, color_c)
      color_c%flag_pvr_colordef = flag
!
      end subroutine set_pvr_colordef_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_colordef_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_colormap_ctl), pointer :: color_c
!
      call c_f_pointer(blk_ptr, color_c)
      exit_pvr_colordef_ctl_flag_c = color_c%flag_pvr_colordef
!
      end function exit_pvr_colordef_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_colordef_ctl_items_c(blk_ptr, c_buf)
!
      use ctl_data_pvr_colormap_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(pvr_colormap_ctl), pointer :: color_c
!
      call c_f_pointer(blk_ptr, color_c)
      call read_pvr_colordef_ctl_items(color_c, c_buf)
!
      end subroutine read_pvr_colordef_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_pvr_colormap_IO
