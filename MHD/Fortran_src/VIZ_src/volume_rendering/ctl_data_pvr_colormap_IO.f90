!>@file   ctl_data_pvr_colormap_IO.f90
!!@brief  module ctl_data_pvr_colormap_IO
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief colormap control data for parallel volume rendering
!!
!!@verbatim
!!      integer(kind = kint)                                            &
!!     &            function max_label_pvr_colormap_ctl(length_base)
!!        integer(kind = kint), intent(in) :: length_base
!!      subroutine init_pvr_colordef_ctl_labels(hd_block, color)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_colormap_ctl), intent(inout) :: color
!!      subroutine read_pvr_colordef_ctl_items(color, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_colormap_ctl), intent(inout) :: color
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_pvr_colordef_ctl_items(maxlen, color, level)
!!        integer(kind = kint), intent(in) :: maxlen
!!        type(pvr_colormap_ctl), intent(in) :: color
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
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
!
      module ctl_data_pvr_colormap_IO
!
      use m_precision
!
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_view_transfer
      use t_control_array_character
      use t_control_array_real
      use t_control_array_real2
      use t_control_array_real3
      use t_ctl_data_pvr_colormap
      use skip_comment_f
!
      implicit  none
!
!     3rd level for colormap
!
      character(len=kchara), parameter, private                         &
     &        :: hd_colormap_mode =     'colormap_mode_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_background_color =  'background_color_ctl'
!
      character(len=kchara), parameter, private                         &
     &        :: hd_lic_color_fld =  'LIC_color_field'
      character(len=kchara), parameter, private                         &
     &        :: hd_lic_color_comp =  'LIC_color_componenet'
      character(len=kchara), parameter, private                         &
     &        :: hd_lic_opacity_fld =  'LIC_transparent_field'
      character(len=kchara), parameter, private                         &
     &        :: hd_lic_opacity_comp =  'LIC_transparent_componenet'
!
      character(len=kchara), parameter, private                         &
     &        :: hd_data_mapping = 'data_mapping_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_pvr_range_min = 'range_min_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_pvr_range_max = 'range_max_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_colortable = 'color_table_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_opacity_style = 'opacity_style_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_constant_opacity = 'constant_opacity_ctl'
      character(len=kchara), parameter, private                         &
     &        :: hd_linear_opacity = 'linear_opacity_ctl'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_colordef_ctl_items(color, c_buf)
!
      type(pvr_colormap_ctl), intent(inout) :: color
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_array_r2(c_buf%id_file, hd_colortable,          &
     &                           color%colortbl_ctl, c_buf)
      call read_control_array_r2(c_buf%id_file, hd_linear_opacity,      &
     &                           color%linear_opacity_ctl, c_buf)
!
      call read_chara_ctl_type(c_buf, hd_lic_color_fld,                 &
     &                         color%lic_color_fld_ctl)
      call read_chara_ctl_type(c_buf, hd_lic_color_comp,                &
     &                         color%lic_color_comp_ctl)
      call read_chara_ctl_type(c_buf, hd_lic_opacity_fld,               &
     &                         color%lic_opacity_fld_ctl)
      call read_chara_ctl_type(c_buf, hd_lic_opacity_comp,              &
     &                         color%lic_opacity_comp_ctl)
!
      call read_chara_ctl_type(c_buf, hd_colormap_mode,                 &
     &                         color%colormap_mode_ctl)
      call read_chara_ctl_type(c_buf, hd_data_mapping,                  &
     &                         color%data_mapping_ctl)
      call read_chara_ctl_type(c_buf, hd_opacity_style,                 &
     &                         color%opacity_style_ctl)
!
      call read_real_ctl_type(c_buf, hd_pvr_range_min,                  &
     &                        color%range_min_ctl)
      call read_real_ctl_type(c_buf, hd_pvr_range_max,                  &
     &                        color%range_max_ctl)
      call read_real_ctl_type(c_buf, hd_constant_opacity,               &
     &                        color%fix_opacity_ctl)
      call read_real3_ctl_type(c_buf, hd_background_color,              &
     &                         color%background_color_ctl)
!
      end subroutine read_pvr_colordef_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_colordef_ctl_items(maxlen, color, c_buf)
!
      use write_control_elements
!
      integer(kind = kint), intent(in) :: maxlen
      type(pvr_colormap_ctl), intent(in) :: color
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       color%block_name)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%colormap_mode_ctl)
      call write_real3_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%background_color_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%lic_color_fld_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%lic_color_comp_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%lic_opacity_fld_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%lic_opacity_comp_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%data_mapping_ctl)
      call write_control_array_r2(c_buf%id_file, c_buf%level,           &
     &                          color%colortbl_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          color%opacity_style_ctl)
      call write_control_array_r2(c_buf%id_file, c_buf%level,           &
     &                            color%linear_opacity_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         color%fix_opacity_ctl)
!
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         color%range_min_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         color%range_max_ctl)
!
      end subroutine write_pvr_colordef_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_colordef_ctl_labels(hd_block, color)
!
      character(len=kchara), intent(in) :: hd_block
      type(pvr_colormap_ctl), intent(inout) :: color
!
!
      color%block_name = hd_block
      call init_r2_ctl_array_label(hd_colortable,                       &
     &                             color%colortbl_ctl)
      call init_r2_ctl_array_label(hd_linear_opacity,                   &
     &                             color%linear_opacity_ctl)
!
      call init_chara_ctl_item_label(hd_lic_color_fld,                  &
     &                               color%lic_color_fld_ctl)
      call init_chara_ctl_item_label(hd_lic_color_comp,                 &
     &                               color%lic_color_comp_ctl)
      call init_chara_ctl_item_label(hd_lic_opacity_fld,                &
     &                               color%lic_opacity_fld_ctl)
      call init_chara_ctl_item_label(hd_lic_opacity_comp,               &
     &                               color%lic_opacity_comp_ctl)
!
      call init_chara_ctl_item_label(hd_colormap_mode,                  &
     &                               color%colormap_mode_ctl)
      call init_chara_ctl_item_label(hd_data_mapping,                   &
     &                               color%data_mapping_ctl)
      call init_chara_ctl_item_label(hd_opacity_style,                  &
     &                               color%opacity_style_ctl)
!
      call init_real_ctl_item_label(hd_pvr_range_min,                   &
     &                              color%range_min_ctl)
      call init_real_ctl_item_label(hd_pvr_range_max,                   &
     &                              color%range_max_ctl)
      call init_real_ctl_item_label(hd_constant_opacity,                &
     &                              color%fix_opacity_ctl)
      call init_real3_ctl_item_label(hd_background_color,               &
     &                               color%background_color_ctl)
!
      end subroutine init_pvr_colordef_ctl_labels
!
!  ---------------------------------------------------------------------
!
      integer(kind = kint)                                              &
     &            function max_label_pvr_colormap_ctl(length_base)
!
      integer(kind = kint), intent(in) :: length_base
      integer(kind = kint) :: maxlen
!
      maxlen = max(maxlen, len_trim(hd_lic_color_fld))
      maxlen = max(maxlen, len_trim(hd_lic_color_comp))
      maxlen = max(maxlen, len_trim(hd_lic_opacity_fld))
      maxlen = max(maxlen, len_trim(hd_lic_opacity_comp))
      maxlen = max(maxlen, len_trim(hd_data_mapping))
      maxlen = max(maxlen, len_trim(hd_opacity_style))
      maxlen = max(maxlen, len_trim(hd_constant_opacity))
      maxlen = max(maxlen, len_trim(hd_pvr_range_min))
      maxlen = max(maxlen, len_trim(hd_pvr_range_max))
      maxlen = max(maxlen, len_trim(hd_colormap_mode))
      maxlen = max(maxlen, len_trim(hd_background_color))
!
      max_label_pvr_colormap_ctl = maxlen
!
      end function max_label_pvr_colormap_ctl
!
!   --------------------------------------------------------------------
!
      end module ctl_data_pvr_colormap_IO
