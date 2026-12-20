!>@file   ctl_data_LIC_PVR_IO_wrap.f90
!!        module ctl_data_LIC_PVR_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in Dec., 2026
!!
!>@brief  control data for resolutions of spherical shell
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_lic_pvr(id_ctl, hd_block,         &
!!     &                                   file_name, lic_pvr_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(lic_pvr_control), intent(inout), target :: lic_pvr_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_block_lic_pvr(id_ctl, hd_block,        &
!!     &                                       file_name, lic_pvr_c,    &
!!     &                                       c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(lic_pvr_control), intent(inout), target :: lic_pvr_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!begin LIC_rendering   (BMP or PNG)
!!  updated_sign         go
!!  lic_file_prefix      pvr_temp
!!  lic_output_format    PNG
!!  monitoring_mode      YES
!!
!!  begin LIC_ctl
!!    LIC_field    magnetic_field
!!
!!    color_field         magnetic_field
!!    color_component     amplitude
!!
!!!    opacity_field       magnetic_field
!!!    opacity_component   amplitude
!!
!!    begin viz_repartition_ctl
!!     ...
!!    end viz_repartition_ctl
!!
!!    array masking_control
!!      begin masking_control
!!        masking_field        magnetic_field
!!        masking_component    magnetic_field
!!        array masking_range
!!          masking_range       0.5    0.8
!!          ...
!!        end array masking_range
!!      end masking_control
!!      ...
!!    end array masking_control
!!
!!    begin cube_noise_ctl
!!      ...
!!    end cube_noise_ctl
!!
!!    begin kernel_ctl
!!      ...
!!    end kernel_ctl
!!
!!    vr_sample_mode         'fixed_size'
!!    step_size              0.005
!!
!!    normalization_type     'set_by_control'
!!    normalization_value     20.0
!!  end LIC_ctl
!!
!!  file rendering_ctl     ctl_lic_rendering
!!  begin rendering_ctl
!!    stereo_imaging       YES
!!    anaglyph_switch      NO
!!    quilt_3d_imaging     YES
!!    begin plot_area_ctl
!!     ...
!!    end  plot_area_ctl
!!!
!!    begin view_transform_ctl
!!     ...
!!    end view_transform_ctl
!!
!!    begin lighting_ctl
!!     ...
!!    end lighting_ctl
!!
!!    begin colormap_ctl
!!     ...
!!    end   colormap_ctl
!!!
!!    begin colorbar_ctl
!!     ...
!!    end colorbar_ctl
!!!
!!    begin quilt_image_ctl
!!     ...
!!    end quilt_image_ctl
!!
!!    begin snapshot_movie_ctl
!!     ...
!!    end snapshot_movie_ctl
!!  end rendering_ctl
!!end LIC_rendering
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_LIC_PVR_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_LIC_PVR
!
      implicit  none
!
      private :: read_ctl_block_lic_pvr_c
      private :: read_ctl_file_lic_pvr_c
!
      private :: set_lic_pvr_ctl_flag_c
      private :: exit_lic_pvr_ctl_flag_c
      private :: read_lic_pvr_ctl_items_c
      private :: write_lic_pvr_ctl_items_c
      private :: init_lic_pvr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_lic_pvr(id_ctl, hd_block,           &
     &                                   file_name, lic_pvr_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(lic_pvr_control), intent(inout), target :: lic_pvr_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_ctl, hd_block,          &
     &                             file_name, c_loc(lic_pvr_c), c_buf,  &
     &                             read_ctl_file_lic_pvr_c,             &
     &                             read_ctl_block_lic_pvr_c)
!
      end subroutine sel_read_ctl_block_lic_pvr
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_lic_pvr(id_ctl, hd_block,          &
     &                                       file_name, lic_pvr_c,      &
     &                                       c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(lic_pvr_control), intent(in), target :: lic_pvr_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_ctl, hd_block,          &
    &                              file_name, c_loc(lic_pvr_c), c_buf,  &
    &                              write_lic_pvr_ctl_items_c,           &
    &                              exit_lic_pvr_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_lic_pvr
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_lic_pvr_c(hd_block, blk_ptr, c_buf)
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
     &                       read_ctl_block_lic_pvr_c,                  &
     &                       init_lic_pvr_ctl_label_c,                  &
     &                       exit_lic_pvr_ctl_flag_c)
!
      end subroutine read_ctl_file_lic_pvr_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_lic_pvr_c(id_ctl, hd_block,             &
     &                                    blk_ptr, c_buf)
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
      call read_control_block_loop(id_ctl, hd_block, blk_ptr, c_buf,    &
     &                             read_lic_pvr_ctl_items_c,            &
     &                             set_lic_pvr_ctl_flag_c,              &
     &                             exit_lic_pvr_ctl_flag_c)
!
      end subroutine read_ctl_block_lic_pvr_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_lic_pvr_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(lic_pvr_control), pointer :: lic_pvr_c
!
      call c_f_pointer(blk_ptr, lic_pvr_c)
      lic_pvr_c%flag_lic_pvr_ctl = flag
!
      end subroutine set_lic_pvr_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_lic_pvr_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(lic_pvr_control), pointer :: lic_pvr_c
!
      call c_f_pointer(blk_ptr, lic_pvr_c)
      exit_lic_pvr_ctl_flag_c = lic_pvr_c%flag_lic_pvr_ctl
!
      end function exit_lic_pvr_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_lic_pvr_ctl_items_c(id_ctl, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(lic_pvr_control), pointer :: lic_pvr_c
!
      call c_f_pointer(blk_ptr, lic_pvr_c)
      call read_lic_pvr_ctl_items(id_ctl, lic_pvr_c, c_buf)
!
      end subroutine read_lic_pvr_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_lic_pvr_ctl_items_c(id_ctl, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(lic_pvr_control), pointer :: lic_pvr_c
!
      call c_f_pointer(blk_ptr, lic_pvr_c)
      call write_lic_pvr_ctl_items(id_ctl, lic_pvr_c, c_buf)
!
      end subroutine write_lic_pvr_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_lic_pvr_ctl_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(lic_pvr_control), pointer :: lic_pvr_c
!
      call c_f_pointer(blk_ptr, lic_pvr_c)
      call init_lic_pvr_ctl_label(hd_block, lic_pvr_c)
!
      end subroutine init_lic_pvr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_LIC_PVR_IO_wrap
