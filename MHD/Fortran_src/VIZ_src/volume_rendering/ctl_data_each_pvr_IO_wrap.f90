!>@file   ctl_data_each_pvr_IO_wrap.f90
!!        module ctl_data_each_pvr_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_each_pvr(icount, id_ctl,          &
!!     &                                       hd_block, file_name,     &
!!     &                                       pvr_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(pvr_parameter_ctl), intent(inout), target :: pvr_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_block_each_pvr(icount, id_ctl,         &
!!     &                                        hd_block, file_name,    &
!!     &                                        pvr_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(pvr_parameter_ctl), intent(inout), target :: pvr_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!
!!     example of control for Kemo's volume rendering
!!
!!begin volume_rendering   (BMP or PNG)
!!  updated_sign         go
!!  pvr_file_prefix      pvr_temp
!!  pvr_output_format    PNG
!!  monitoring_mode      YES
!!
!!  stereo_imaging       YES
!!  anaglyph_switch      NO
!!  quilt_3d_imaging     YES
!!!
!!  output_field    temperature
!!  output_component     scalar
!!!
!!  begin plot_area_ctl
!!   ...
!!  end  plot_area_ctl
!!!
!!  begin view_transform_ctl
!!   ...
!!  end view_transform_ctl
!!
!!  begin pvr_color_ctl
!!   ...
!!  end   pvr_color_ctl
!!!
!!  begin lighting_ctl
!!   ...
!!  end lighting_ctl
!!
!!  begin colorbar_ctl
!!   ...
!!  end colorbar_ctl
!!!
!!  array section_ctl
!!    file surface_define     ctl_psf_eq
!!    begin surface_define
!!      ...
!!    end surface_define
!!  end array section_ctl
!!!
!!  array isosurface_ctl
!!    begin isosurface_ctl
!!      isosurf_value       0.3
!!      opacity_ctl         0.9
!!      surface_direction   normal
!!    end isosurface_ctl
!!     ...
!!  end array isosurface_ctl
!!!
!!  begin quilt_image_ctl
!!   ...
!!  end quilt_image_ctl
!!!
!!  begin snapshot_movie_ctl
!!   ...
!!  end snapshot_movie_ctl
!!end volume_rendering
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_each_pvr_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_4_pvr
!
      implicit  none
!
      private :: read_ctl_file_each_pvr_c
      private :: read_ctl_data_each_pvr_c
!
      private :: set_pvr_ctl_flag_c
      private :: exit_pvr_ctl_flag_c
      private :: read_pvr_ctl_items_c
      private :: write_pvr_ctl_c
      private :: init_pvr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_each_pvr(icount, id_ctl,            &
     &                                       hd_block, file_name,       &
     &                                       pvr_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(pvr_parameter_ctl), intent(inout), target :: pvr_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, id_ctl, hd_block,          &
     &                              file_name, c_loc(pvr_ctl), c_buf,   &
     &                              read_ctl_file_each_pvr_c,           &
     &                              read_ctl_data_each_pvr_c)
!
      end subroutine sel_read_ctl_block_each_pvr
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_each_pvr(icount, id_ctl,           &
     &                                        hd_block, file_name,      &
     &                                        pvr_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(pvr_parameter_ctl), intent(in), target :: pvr_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, id_ctl, hd_block,          &
    &                               file_name, c_loc(pvr_ctl), c_buf,   &
    &                               write_pvr_ctl_c,                    &
    &                               exit_pvr_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_each_pvr
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_each_pvr(hd_block, pvr_ctl, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(pvr_parameter_ctl), intent(inout), target :: pvr_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
      call read_ctl_file_each_pvr_c(hd_block, c_loc(pvr_ctl), c_buf)
!
      end subroutine read_ctl_file_each_pvr
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_each_pvr_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_each_pvr_c,                  &
     &                       init_pvr_ctl_label_c,                      &
     &                       exit_pvr_ctl_flag_c)
!
      end subroutine read_ctl_file_each_pvr_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_each_pvr_c(id_ctl, hd_block,             &
     &                                       blk_ptr, c_buf)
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
     &                             read_pvr_ctl_items_c,                &
     &                             set_pvr_ctl_flag_c,                  &
     &                             exit_pvr_ctl_flag_c)
!
      end subroutine read_ctl_data_each_pvr_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_parameter_ctl), pointer :: pvr_ctl
!
      call c_f_pointer(blk_ptr, pvr_ctl)
      pvr_ctl%flag_pvr_ctl = flag
!
      end subroutine set_pvr_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_parameter_ctl), pointer :: pvr_ctl
!
      call c_f_pointer(blk_ptr, pvr_ctl)
      exit_pvr_ctl_flag_c = pvr_ctl%flag_pvr_ctl
!
      end function exit_pvr_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_ctl_items_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_parameter_ctl), pointer :: pvr_ctl
!
      call c_f_pointer(blk_ptr, pvr_ctl)
      call read_pvr_ctl_items(id_ctl, pvr_ctl, c_buf)
!
      end subroutine read_pvr_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_parameter_ctl), pointer :: pvr_ctl
!
      call c_f_pointer(blk_ptr, pvr_ctl)
      call write_pvr_ctl(id_ctl, pvr_ctl, c_buf)
!
      end subroutine write_pvr_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_each_pvr_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_parameter_ctl), pointer :: pvr_ctl
!
      call c_f_pointer(blk_ptr, pvr_ctl)
      call init_pvr_ctl_label(hd_block, pvr_ctl)
!
      end subroutine init_pvr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_each_pvr_IO_wrap
