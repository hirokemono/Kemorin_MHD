!>@file   ctl_data_map_render_IO_wrap.f90
!!        module ctl_data_map_render_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_map_rendering(icount, id_ctl, hd_block, &
!!     &                                      file_name, map_c, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(map_ctl), intent(inout), target :: map_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_map_rendering(icount, id_ctl,          &
!!     &                                       hd_block, file_name,     &
!!     &                                       map_c, c_buf)
!!      subroutine write_ctl_file_map_rendering(id_ctl, file_name,      &
!!     &                                        map_c)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(map_ctl), intent(inout), target :: map_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!!! example of control for Kemo's surface rendering
!!
!!  begin cross_section_ctl
!!    map_image_prefix       'map'
!!    map_image_format        PNG
!!
!!    output_field       magnetic_field
!!    output_component   r
!!
!!    isoline_field       magnetic_field
!!    isoline_component   r
!!
!!    begin section_ctl
!!      file surface_define     ctl_psf_eq
!!      begin surface_define
!!        ...
!!      end surface_define
!!
!!      zeroline_switch_ctl           On
!!      isoline_color_mode      color, white, or black
!!      isoline_number_ctl            20
!!      isoline_range_ctl          -0.5   0.5
!!    isoline_width_ctl             1.5
!!    grid_width_ctl                1.0
!!
!!      tangent_cylinder_switch_ctl   On
!!      inner_radius_ctl              0.53846
!!      outer_radius_ctl              1.53846
!!    end section_ctl
!!
!!    begin map_projection_ctl
!!      begin image_size_ctl
!!        x_pixel_ctl  640
!!        y_pixel_ctl  480
!!      end image_size_ctl
!!
!!      begin projection_matrix_ctl
!!        perspective_xy_ratio_ctl   1.0
!!        horizontal_range_ctl       -2.4   2.4
!!        vertical_range_ctl         -1.2   1.2
!!      end projection_matrix_ctl
!!    end map_projection_ctl
!!
!!    file map_color_ctl    'ctl_color_Br'
!!    begin colormap_ctl
!!      colormap_mode_ctl       rainbow
!!      background_color_ctl    0.0   0.0   0.0
!!
!!      data_mapping_ctl   Colormap_list
!!      array color_table_ctl
!!         ...
!!      end array color_table_ctl
!!    end   colormap_ctl
!!
!!    begin colorbar_ctl
!!      colorbar_switch_ctl    ON
!!      colorbar_position_ctl  'side' or 'bottom'
!!      colorbar_scale_ctl     ON
!!      zeromarker_switch      ON
!!      colorbar_range     0.0   1.0
!!      font_size_ctl         3
!!      num_grid_ctl           4
!!!
!!      axis_label_switch      ON
!!      time_label_switch      ON
!!    end colorbar_ctl
!!  end  cross_section_ctl
!!  
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  
!!      map_image_format:
!!           BMP, png
!!
!!    num_result_comp: number of fields
!!    output_field: (Original name: color_comp and color_subcomp)
!!         field and componenet name for output
!!           x, y, z, radial, elevation, azimuth, cylinder_r, norm
!!           vector, sym_tensor, asym_tensor
!!           spherical_vector, cylindrical_vector
!!    output_value: (Original name: specified_color)
!!
!!    section_method: (original: method)
!!           plane, sphere, ellipsoid, hyperboloid, paraboloid
!!           equation, group
!!    normal_vector: normal vector (for plane)
!!        array normal_vector
!!           ...
!!        end array normal_vector
!!    center_position: position of center (for sphere and plane)
!!        array center_position
!!           ...
!!        end array center_position
!!    radius:  radius of sphere
!!    axial_length: length of axis
!!          (for ellipsoid, hyperboloid, paraboloid)
!!        array axial_length
!!           ...
!!        end array axial_length
!!    coefficients:  coefficients for equation
!!        array coefs_ctl
!!           ...
!!        end array coefs_ctl
!!    group_type:  (Original: defined_style)
!!           node_group or surface_group
!!    group_name:  name of group to plot
!!
!!   field type:
!!     scalar, vector,     sym_tensor, asym_tensor
!!     spherical_vector,   spherical_sym_tensor
!!     cylindrical_vector, cylindrical_sym_tensor
!!     norm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_map_render_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_4_map
!
      implicit  none
!
      private :: read_ctl_file_map_rendering_c
      private :: read_ctl_data_map_render_w_def
      private :: read_ctl_data_map_rendering_c
!
      private :: set_map_rendering_ctl_flag_c
      private :: exit_map_rendering_ctl_flag_c
      private :: read_map_rendering_ctl_c
      private :: write_map_rendering_ctl_c
      private :: init_map_rendering_ctl_label_c
!
      character(len=kchara), parameter, private                         &
     &             :: hd_map_rendering = 'map_rendering_ctl'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_map_rendering(icount, id_ctl, hd_block,   &
     &                                      file_name, map_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(map_ctl), intent(inout), target :: map_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, id_ctl, hd_block,          &
     &                               file_name, c_loc(map_c), c_buf,    &
     &                               read_ctl_file_map_rendering_c,     &
     &                               read_ctl_data_map_rendering_c)
!
      end subroutine sel_read_ctl_map_rendering
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_map_rendering(icount, id_ctl, hd_block,  &
     &                                       file_name, map_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(map_ctl), intent(in), target :: map_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, id_ctl, hd_block,          &
    &                                file_name, c_loc(map_c), c_buf,    &
    &                                write_map_rendering_ctl_c,         &
    &                                exit_map_rendering_ctl_flag_c)
!
      end subroutine sel_write_ctl_map_rendering
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_map_rendering(id_ctl, file_name, map_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      type(map_ctl), intent(in), target :: map_c
!
      type(buffer_for_control) :: new_cbuf
!
      call init_buffer_for_control(id_ctl, file_name, izero, new_cbuf)
      call write_control_file(c_loc(map_c), new_cbuf,                   &
     &                        write_map_rendering_ctl_c)
!
      end subroutine write_ctl_file_map_rendering
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_map_rendering_c(id_ctl, file_name,       &
     &                                       hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(id_ctl, file_name,                         &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_map_render_w_def,            &
     &                       init_map_rendering_ctl_label_c,            &
     &                       exit_map_rendering_ctl_flag_c)
!
      end subroutine read_ctl_file_map_rendering_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_map_render_w_def(id_ctl, hd_block,       &
     &                                          blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_ctl_data_map_rendering_c(id_ctl, hd_block,              &
     &                                   blk_ptr, c_buf)
      if(c_buf%error_file) return
!
      call read_control_block_loop(id_ctl, hd_map_rendering,            &
     &                             blk_ptr, c_buf,                      &
     &                             read_map_rendering_ctl_c,            &
     &                             set_map_rendering_ctl_flag_c,        &
     &                             exit_map_rendering_ctl_flag_c)
      if(c_buf%error_file) return
!
      end subroutine read_ctl_data_map_render_w_def
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_map_rendering_c(id_ctl, hd_block,       &
     &                                         blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(id_ctl, hd_block,                    &
     &                             blk_ptr, c_buf,                      &
     &                             read_map_rendering_ctl_c,            &
     &                             set_map_rendering_ctl_flag_c,        &
     &                             exit_map_rendering_ctl_flag_c)
!
      end subroutine read_ctl_data_map_rendering_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_map_rendering_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(map_ctl), pointer :: map_c
!
      call c_f_pointer(blk_ptr, map_c)
      map_c%flag_map_ctl = flag
!
      end subroutine set_map_rendering_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_map_rendering_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(map_ctl), pointer :: map_c
!
      call c_f_pointer(blk_ptr, map_c)
      exit_map_rendering_ctl_flag_c = map_c%flag_map_ctl
!
      end function exit_map_rendering_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_map_rendering_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_map_rendering_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(map_ctl), pointer :: map_c
!
      call c_f_pointer(blk_ptr, map_c)
      call read_map_control_items(id_ctl, map_c, c_buf)
!
      end subroutine read_map_rendering_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_map_rendering_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_map_rendering_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(map_ctl), pointer :: map_c
!
      call c_f_pointer(blk_ptr, map_c)
      call write_map_control_data(id_ctl, map_c, c_buf)
!
      end subroutine write_map_rendering_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_map_rendering_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_map_rendering_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(map_ctl), pointer :: map_c
!
      call c_f_pointer(blk_ptr, map_c)
      call init_map_control_label(hd_block, map_c)
!
      end subroutine init_map_rendering_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_map_render_IO_wrap
