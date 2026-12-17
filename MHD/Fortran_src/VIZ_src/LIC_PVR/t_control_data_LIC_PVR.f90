!>@file   t_control_data_LIC_PVR.f90
!!@brief  module t_control_data_LIC_PVR
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief control data structure for parallel LIC volume rendering
!!
!!@verbatim
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      subroutine dealloc_lic_pvr_control(lic_pvr_c)
!!        type(lic_pvr_control), intent(inout) :: lic_pvr_c
!!      subroutine dealloc_lic_control_flags(lic_ctl)
!!        type(lic_parameter_ctl), intent(inout) :: lic_ctl
!!
!!      subroutine dup_lic_pvr_ctl_data(org_lic_pvr_c, new_lic_pvr_c)
!!        type(lic_pvr_control), intent(in) ::    org_lic_pvr_c
!!        type(lic_pvr_control), intent(inout) :: new_lic_pvr_c
!!
!!      subroutine init_lic_pvr_ctl_label(hd_block, lic_pvr_c)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(lic_pvr_control), intent(inout) :: lic_pvr_c
!!      subroutine read_lic_pvr_ctl_items(id_control, lic_pvr_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        type(lic_pvr_control), intent(inout) :: lic_pvr_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_lic_pvr_ctl_items(id_control, lic_pvr_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        type(pvr_parameter_ctl), intent(in) :: lic_pvr_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine bcast_lic_pvr_ctl(lic_pvr_c)
!!        type(lic_pvr_control), intent(in) :: lic_pvr_c
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      List of flags
!!
!!    vr_sample_mode:         'fixed_size' or 'element_count'
!!    normalization_type:     'set_by_control' or 'set_by_range'
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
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
!!    array masking_control    1
!!      begin masking_control
!!        masking_field        magnetic_field
!!        masking_component    magnetic_field
!!        array masking_range      1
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
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_LIC_PVR
!
      use m_precision
      use calypso_mpi
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_data_LIC
      use t_control_data_4_pvr
      use t_control_array_character
!
      implicit  none
!
!
      type lic_pvr_control
!>        Control block name
        character(len = kchara) :: block_name = 'LIC_rendering'
!
!>        File prefix of output image file
        type(read_character_item) :: lic_image_prefix_ctl
!>        File format of output image file
        type(read_character_item) :: lic_image_format_ctl
!>        LIC update flag control
        type(read_character_item) :: lic_updated_ctl
!>        monitoring flag control
        type(read_character_item) :: lic_monitoring_ctl
!
!>        external file of control data for rendering of LIC
        character(len = kchara) :: lpvr_file_name
!>        control data for rendering of LIC
        type(pvr_parameter_ctl) :: lpvr_ctl
!>        external file of control data for LIC parameters
        character(len = kchara) :: lic_file_name
!>        control data for LIC parameters
        type(lic_parameter_ctl) :: lic_ctl
!
        logical :: flag_lic_pvr_ctl = .FALSE.
      end type lic_pvr_control
!
      character(len=kchara), parameter, private                         &
     &             :: hd_lic_control = 'LIC_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_lpvr_ctl = 'rendering_ctl'
!
      character(len=kchara), parameter, private                         &
     &             :: hd_lic_file_head =   'lic_file_prefix'
      character(len=kchara), parameter, private                         &
     &             :: hd_lic_out_format =  'lic_image_format'
      character(len=kchara), parameter, private                         &
     &             :: hd_lic_updated_flag = 'updated_sign'
      character(len=kchara), parameter, private                         &
     &             :: hd_lic_monitoring =   'monitoring_mode'
!
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
!      subroutine dealloc_lic_count_data(pvr, lic_ctl)
!
!      type(pvr_parameter_ctl), intent(inout) :: pvr
!      type(lic_parameter_ctl), intent(inout) :: lic_ctl
!
!
!      call dealloc_lic_control_flags(lic_ctl)
!      call deallocate_cont_dat_pvr(pvr)
!
!      end subroutine dealloc_lic_count_data
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_lic_pvr_control(lic_pvr_c)
!
      type(lic_pvr_control), intent(inout) :: lic_pvr_c
!
!
      call deallocate_cont_dat_pvr(lic_pvr_c%lpvr_ctl)
      call dealloc_lic_control_flags(lic_pvr_c%lic_ctl)
!
      lic_pvr_c%lic_image_prefix_ctl%iflag =     0
      lic_pvr_c%lic_image_format_ctl%iflag =     0
      lic_pvr_c%lic_updated_ctl%iflag =          0
      lic_pvr_c%lic_monitoring_ctl%iflag =       0
      lic_pvr_c%flag_lic_pvr_ctl = .FALSE.
!
      end subroutine dealloc_lic_pvr_control
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine dup_lic_pvr_ctl_data(org_lic_pvr_c, new_lic_pvr_c)
!
      type(lic_pvr_control), intent(in) ::    org_lic_pvr_c
      type(lic_pvr_control), intent(inout) :: new_lic_pvr_c
!
!
      new_lic_pvr_c%block_name =       org_lic_pvr_c%block_name
      new_lic_pvr_c%flag_lic_pvr_ctl = org_lic_pvr_c%flag_lic_pvr_ctl
!
      call copy_chara_ctl(org_lic_pvr_c%lic_image_prefix_ctl,           &
     &                    new_lic_pvr_c%lic_image_prefix_ctl)
      call copy_chara_ctl(org_lic_pvr_c%lic_image_format_ctl,           &
     &                    new_lic_pvr_c%lic_image_format_ctl)
      call copy_chara_ctl(org_lic_pvr_c%lic_updated_ctl,                &
     &                    new_lic_pvr_c%lic_updated_ctl)
      call copy_chara_ctl(org_lic_pvr_c%lic_monitoring_ctl,             &
     &                    new_lic_pvr_c%lic_monitoring_ctl)
!
      call dup_pvr_ctl(org_lic_pvr_c%lpvr_ctl, new_lic_pvr_c%lpvr_ctl)
      call dup_lic_control_data(org_lic_pvr_c%lic_ctl,                  &
     &                          new_lic_pvr_c%lic_ctl)
!
      end subroutine dup_lic_pvr_ctl_data
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine init_lic_pvr_ctl_label(hd_block, lic_pvr_c)
!
      use t_control_array_character
      use ctl_data_LIC_IO
      use ctl_data_each_pvr_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(lic_pvr_control), intent(inout) :: lic_pvr_c
!
      lic_pvr_c%block_name = hd_block
      call init_lic_control_label(hd_lic_control, lic_pvr_c%lic_ctl)
      call init_pvr_ctl_label(hd_block, lic_pvr_c%lpvr_ctl)
!
!  Overwrite control lavels in pvr control structure
      call init_chara_ctl_item_label(hd_lic_file_head,                  &
     &                               lic_pvr_c%lic_image_prefix_ctl)
      call init_chara_ctl_item_label(hd_lic_out_format,                 &
     &                               lic_pvr_c%lic_image_format_ctl)
      call init_chara_ctl_item_label(hd_lic_updated_flag,               &
     &                               lic_pvr_c%lic_updated_ctl)
      call init_chara_ctl_item_label(hd_lic_monitoring,                 &
     &                               lic_pvr_c%lic_monitoring_ctl)
!
      end subroutine init_lic_pvr_ctl_label
!
!  ---------------------------------------------------------------------
!
      subroutine read_lic_pvr_ctl_items(id_control, lic_pvr_c, c_buf)
!
      use ctl_data_LIC_param_IO_wrap
      use ctl_data_each_pvr_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
!
      type(lic_pvr_control), intent(inout) :: lic_pvr_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call s_read_lic_control_data(id_control, hd_lic_control,          &
     &    lic_pvr_c%lic_file_name, lic_pvr_c%lic_ctl, c_buf)
      if(c_buf%error_file) return
      call sel_read_ctl_block_lic_params(id_control, hd_lic_control,    &
     &    lic_pvr_c%lpvr_file_name, lic_pvr_c%lic_ctl, c_buf)
      if(c_buf%error_file) return
!
      call sel_read_ctl_block_each_pvr(iminus, id_control, hd_lpvr_ctl, &
     &    lic_pvr_c%lpvr_file_name, lic_pvr_c%lpvr_ctl, c_buf)
      if(c_buf%error_file) return
!
      call read_chara_ctl_type(c_buf, hd_lic_file_head,                 &
     &                         lic_pvr_c%lic_image_prefix_ctl)
      call read_chara_ctl_type(c_buf, hd_lic_file_head,                 &
     &                         lic_pvr_c%lic_image_format_ctl)
!
      call read_chara_ctl_type(c_buf, hd_lic_updated_flag,              &
     &                         lic_pvr_c%lic_updated_ctl)
      call read_chara_ctl_type(c_buf, hd_lic_monitoring,                &
     &                         lic_pvr_c%lic_monitoring_ctl)
!
      end subroutine read_lic_pvr_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine write_lic_pvr_ctl_items(id_control, lic_pvr_c, c_buf)
!
      use write_control_elements
      use ctl_data_each_pvr_IO_wrap
      use ctl_data_LIC_param_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      type(lic_pvr_control), intent(in) :: lic_pvr_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(lic_pvr_c%flag_lic_pvr_ctl .eqv. .FALSE.) return
!
      maxlen = len_trim(hd_lic_file_head)
      maxlen = max(maxlen, len_trim(hd_lic_out_format))
      maxlen = max(maxlen, len_trim(hd_lic_updated_flag))
      maxlen = max(maxlen, len_trim(hd_lic_monitoring))
!
      c_buf%level = write_begin_flag_for_ctl(id_control, c_buf%level,   &
     &                                       lic_pvr_c%block_name)
!
      call write_chara_ctl_type(id_control, c_buf%level, maxlen,        &
     &                          lic_pvr_c%lic_image_prefix_ctl)
      call write_chara_ctl_type(id_control, c_buf%level, maxlen,        &
     &                          lic_pvr_c%lic_image_format_ctl)
      call write_chara_ctl_type(id_control, c_buf%level, maxlen,        &
     &                          lic_pvr_c%lic_updated_ctl)
      call write_chara_ctl_type(id_control, c_buf%level, maxlen,        &
     &                          lic_pvr_c%lic_monitoring_ctl)
!
      call sel_write_ctl_block_lic_params(id_control, hd_lic_control,   &
     &    lic_pvr_c%lic_file_name, lic_pvr_c%lic_ctl, c_buf)
!
      call sel_write_ctl_block_each_pvr(iminus, id_control,             &
     &    hd_lpvr_ctl, lic_pvr_c%lpvr_file_name,lic_pvr_c%lpvr_ctl,     &
     &    c_buf)
!
      c_buf%level =  write_end_flag_for_ctl(id_control, c_buf%level,    &
     &                                      lic_pvr_c%block_name)
!
      end subroutine write_lic_pvr_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine bcast_lic_pvr_ctl(lic_pvr_c)
!
      use calypso_mpi_logical
      use calypso_mpi_char
      use transfer_to_long_integers
      use bcast_control_arrays
      use bcast_control_data_4_lic
      use bcast_control_data_4_pvr
!
      type(lic_pvr_control), intent(inout) :: lic_pvr_c
!
      call calypso_mpi_bcast_one_logical(lic_pvr_c%flag_lic_pvr_ctl, 0)
      call calypso_mpi_bcast_character(lic_pvr_c%block_name,            &
     &                                 cast_long(kchara), 0)
!
      call calypso_mpi_bcast_character(lic_pvr_c%lpvr_file_name,        &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_character(lic_pvr_c%lic_file_name,         &
     &                                 cast_long(kchara), 0)
!
      call bcast_ctl_type_c1(lic_pvr_c%lic_image_prefix_ctl)
      call bcast_ctl_type_c1(lic_pvr_c%lic_image_format_ctl)
      call bcast_ctl_type_c1(lic_pvr_c%lic_updated_ctl)
      call bcast_ctl_type_c1(lic_pvr_c%lic_monitoring_ctl)
!
      call bcast_lic_control_data(lic_pvr_c%lic_ctl)
      call bcast_vr_psf_ctl(lic_pvr_c%lpvr_ctl)
!
      end subroutine bcast_lic_pvr_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_LIC_PVR
!
