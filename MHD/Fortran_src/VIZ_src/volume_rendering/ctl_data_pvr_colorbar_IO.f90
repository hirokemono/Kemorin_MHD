!>@file   ctl_data_pvr_colorbar_IO.f90
!!@brief  module ctl_data_pvr_colorbar_IO
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief colormap control data for parallel volume rendering
!!
!!@verbatim
!!      integer(kind = kint)                                            &
!!     &            function max_label_pvr_colorbar_ctl(length_base)
!!        integer(kind = kint), intent(in) :: length_base
!!      subroutine init_pvr_colorbar_ctl_label(hd_block, cbar_ctl)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_colorbar_ctl), intent(inout) :: cbar_ctl
!!      subroutine read_pvr_colorbar_ctl_items(cbar_ctl, c_buf)
!!        type(pvr_colorbar_ctl), intent(inout) :: cbar_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_pvr_colorbar_ctl_items(maxlen, cbar_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: maxlen
!!        type(pvr_colorbar_ctl), intent(in) :: cbar_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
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
!
      module ctl_data_pvr_colorbar_IO
!
      use m_precision
      use calypso_mpi
!
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_view_transfer
      use t_control_array_character
      use t_control_array_integer
      use t_control_array_real2
      use t_ctl_data_pvr_colorbar
      use skip_comment_f
!
      implicit  none
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_colorbar_switch = 'colorbar_switch_ctl'
      character(len=kchara), parameter, private                         &
     &                  :: hd_colorbar_scale = 'colorbar_scale_ctl'
      character(len=kchara), parameter, private                         &
     &                  :: hd_cbar_position = 'colorbar_position_ctl'
      character(len=kchara), parameter, private                         &
     &                  :: hd_pvr_font_size = 'font_size_ctl'
      character(len=kchara), parameter, private                         &
     &                  :: hd_pvr_numgrid_cbar = 'num_grid_ctl'
      character(len=kchara), parameter, private                         &
     &                  :: hd_zeromarker_switch = 'zeromarker_switch'
      character(len=kchara), parameter, private                         &
     &                  :: hd_cbar_range = 'colorbar_range'
!
      character(len=kchara), parameter, private                         &
     &                  :: hd_axis_switch = 'axis_label_switch'
      character(len=kchara), parameter, private                         &
     &                  :: hd_time_switch = 'time_label_switch'
      character(len=kchara), parameter, private                         &
     &                  :: hd_mapgrid_switch = 'map_grid_switch'
!
!      Deprecated label
      character(len=kchara), parameter, private                         &
     &                  :: hd_zeromarker_flag = 'iflag_zeromarker'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_colorbar_ctl_items(cbar_ctl, c_buf)
!
      type(pvr_colorbar_ctl), intent(inout) :: cbar_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_integer_ctl_type(c_buf, hd_pvr_font_size,               &
     &                           cbar_ctl%font_size_ctl)
      call read_integer_ctl_type(c_buf, hd_pvr_numgrid_cbar,            &
     &                           cbar_ctl%ngrid_cbar_ctl)
!
      call read_chara_ctl_type(c_buf, hd_colorbar_switch,               &
     &                         cbar_ctl%colorbar_switch_ctl)
      call read_chara_ctl_type(c_buf, hd_colorbar_scale,                &
     &                         cbar_ctl%colorbar_scale_ctl)
      call read_chara_ctl_type(c_buf, hd_cbar_position,                 &
     &                         cbar_ctl%colorbar_position_ctl)
!
      call read_chara_ctl_type(c_buf, hd_zeromarker_switch,             &
     &                         cbar_ctl%zeromarker_flag_ctl)
      call read_chara_ctl_type(c_buf, hd_zeromarker_flag,               &
     &                         cbar_ctl%zeromarker_flag_ctl)
!
      call read_chara_ctl_type(c_buf, hd_axis_switch,                   &
     &                         cbar_ctl%axis_switch_ctl)
      call read_chara_ctl_type(c_buf, hd_time_switch,                   &
     &                         cbar_ctl%time_switch_ctl)
      call read_chara_ctl_type(c_buf, hd_mapgrid_switch,                &
     &                         cbar_ctl%mapgrid_switch_ctl)
!
      call read_real2_ctl_type(c_buf, hd_cbar_range,                    &
     &                         cbar_ctl%cbar_range_ctl)
!
      end subroutine read_pvr_colorbar_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_colorbar_ctl_items(maxlen, cbar_ctl, c_buf)
!
      use write_control_elements
!
      integer(kind = kint), intent(in) :: maxlen
      type(pvr_colorbar_ctl), intent(in) :: cbar_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%colorbar_switch_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%colorbar_scale_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%colorbar_position_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%zeromarker_flag_ctl)
      call write_real2_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%cbar_range_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbar_ctl%font_size_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbar_ctl%ngrid_cbar_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%axis_switch_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%time_switch_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbar_ctl%mapgrid_switch_ctl)
!
      end subroutine write_pvr_colorbar_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_colorbar_ctl_label(hd_block, cbar_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(pvr_colorbar_ctl), intent(inout) :: cbar_ctl
!
!
      cbar_ctl%block_name = hd_block
      call init_int_ctl_item_label(hd_pvr_font_size,                    &
     &                             cbar_ctl%font_size_ctl)
      call init_int_ctl_item_label(hd_pvr_numgrid_cbar,                 &
     &                             cbar_ctl%ngrid_cbar_ctl)
!
!
      call init_chara_ctl_item_label(hd_colorbar_switch,                &
     &                               cbar_ctl%colorbar_switch_ctl)
      call init_chara_ctl_item_label(hd_colorbar_scale,                 &
     &                               cbar_ctl%colorbar_scale_ctl)
      call init_chara_ctl_item_label(hd_cbar_position,                  &
     &                               cbar_ctl%colorbar_position_ctl)
      call init_chara_ctl_item_label(hd_zeromarker_switch,              &
     &                               cbar_ctl%zeromarker_flag_ctl)
!
      call init_chara_ctl_item_label(hd_axis_switch,                    &
     &                               cbar_ctl%axis_switch_ctl)
      call init_chara_ctl_item_label(hd_time_switch,                    &
     &                               cbar_ctl%time_switch_ctl)
      call init_chara_ctl_item_label(hd_mapgrid_switch,                 &
     &                               cbar_ctl%mapgrid_switch_ctl)
!
      call init_real2_ctl_item_label(hd_cbar_range,                     &
     &                               cbar_ctl%cbar_range_ctl)
!
      end subroutine init_pvr_colorbar_ctl_label
!
!  ---------------------------------------------------------------------
!
      integer(kind = kint)                                              &
     &            function max_label_pvr_colorbar_ctl(length_base)
!
      integer(kind = kint), intent(in) :: length_base
      integer(kind = kint) :: maxlen
!
      maxlen = max(maxlen, len_trim(hd_colorbar_switch))
      maxlen = max(maxlen, len_trim(hd_pvr_font_size))
      maxlen = max(maxlen, len_trim(hd_pvr_numgrid_cbar))
      maxlen = max(maxlen, len_trim(hd_colorbar_scale))
      maxlen = max(maxlen, len_trim(hd_cbar_position))
      maxlen = max(maxlen, len_trim(hd_zeromarker_switch))
      maxlen = max(maxlen, len_trim(hd_axis_switch))
      maxlen = max(maxlen, len_trim(hd_time_switch))
      maxlen = max(maxlen, len_trim(hd_mapgrid_switch))
      maxlen = max(maxlen, len_trim(hd_cbar_range))
!
      max_label_pvr_colorbar_ctl = maxlen
!
      end function max_label_pvr_colorbar_ctl
!
!   --------------------------------------------------------------------
!
      end module ctl_data_pvr_colorbar_IO
