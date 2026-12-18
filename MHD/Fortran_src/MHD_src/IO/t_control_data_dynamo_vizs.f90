!>@file   t_control_data_dynamo_vizs.f90
!!@brief  module t_control_data_dynamo_vizs
!!
!!@author H. Matsui
!!@date Programmed in Nov., 2017
!
!> @brief Control data structure for zonal mean visualization controls
!!
!!@verbatim
!!      subroutine init_dynamo_viz_control(hd_block, zm_ctls)
!!      subroutine read_dynamo_viz_control(id_control, hd_block,        &
!!     &                                   zm_ctls, c_buf)
!!      subroutine read_dynamo_viz_ctl_items(id_control, zm_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_dynamo_viz_control(id_control, zm_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine dealloc_dynamo_viz_control(zm_ctls)
!!        type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  begin dynamo_vizs_control
!!    begin crustal_filtering_ctl
!!      truncation_degree_ctl        13
!!    end crustal_filtering_ctl
!!
!!    file  zonal_mean_section_ctl
!!    begin  zonal_RMS_section_ctl
!!      ....
!!    end zonal_RMS_section_ctl
!!
!!    array zonal_mean_rendering_ctl
!!      file zonal_mean_rendering_ctl  ctl_zm_Bline
!!      begin  zonal_mean_rendering_ctl
!!        ....
!!      end    zonal_mean_rendering_ctl
!!    end array zonal_mean_rendering_ctl
!!
!!    array zonal_RMS_rendering_ctl
!!      file zonal_RMS_rendering_ctl  ctl_zRMS_Bline
!!      begin  zonal_RMS_rendering_ctl
!!        ....
!!      end    zonal_RMS_rendering_ctl
!!    end array zonal_RMS_rendering_ctl
!!  end dynamo_vizs_control
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
!
      module t_control_data_dynamo_vizs
!
      use m_precision
      use m_constants
!
      use m_machine_parameter
      use t_control_data_sections
      use t_ctl_data_crust_filter
      use t_control_data_maps
!
      implicit  none
!
!
!>      Structures of zonal mean controls
      type sph_dynamo_viz_controls
!>        Block name
        character(len=kchara) :: block_name = 'dynamo_vizs_control'
!>        Structure of crustal filtering of mangeitc field
        type(clust_filtering_ctl) :: crust_filter_ctl
!
!>        Structure of zonal mean sectioning controls
        type(section_controls) :: zm_psf_ctls
!>        Structure of zonal RMS sectioning controls
        type(section_controls) :: zRMS_psf_ctls
!
!>        Structures of map projection controls
        type(map_rendering_controls) :: zm_map_ctls
!>        Structures of map projection controls
        type(map_rendering_controls) :: zRMS_map_ctls
!
        logical :: flag_zm_viz_ctl = .FALSE.
      end type sph_dynamo_viz_controls
!
!     lavel for volume rendering
!
!     Top level
      character(len=kchara), parameter                                  &
     &             :: hd_crustal_filtering = 'crustal_filtering_ctl'
      character(len=kchara), parameter                                  &
     &             :: hd_zm_section = 'zonal_mean_section_ctl'
      character(len=kchara), parameter                                  &
     &             :: hd_zRMS_section = 'zonal_RMS_section_ctl'
      character(len=kchara), parameter                                  &
     &             :: hd_zm_rendering = 'zonal_mean_rendering_ctl'
      character(len=kchara), parameter                                  &
     &             :: hd_zRMS_rendering = 'zonal_RMS_rendering_ctl'
!
      private :: hd_zm_section, hd_zRMS_section
      private :: hd_crustal_filtering
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_dynamo_viz_control(id_control, hd_block,          &
     &                                   zm_ctls, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
      use ctl_array_sections_IO_wrap
      use ctl_array_maps_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(zm_ctls%flag_zm_viz_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_dynamo_viz_ctl_items(id_control, zm_ctls, c_buf)
        if(c_buf%error_file) return
      end do
      zm_ctls%flag_zm_viz_ctl = .TRUE.
!
      end subroutine read_dynamo_viz_control
!
!   --------------------------------------------------------------------
!
      subroutine read_dynamo_viz_ctl_items(id_control, zm_ctls, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
      use ctl_array_sections_IO_wrap
      use ctl_array_maps_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
!
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_crustal_filtering_ctl(id_control, hd_crustal_filtering, &
     &                                zm_ctls%crust_filter_ctl, c_buf)
!
      call sel_read_single_section_ctl(id_control, hd_zm_section,       &
     &                                 zm_ctls%zm_psf_ctls, c_buf)
      if(c_buf%error_file) return
      call sel_read_single_section_ctl(id_control, hd_zRMS_section,     &
     &                                 zm_ctls%zRMS_psf_ctls, c_buf)
      if(c_buf%error_file) return
!
      call sel_read_maps_ctl_array(id_control, hd_zm_rendering,         &
     &                             zm_ctls%zm_map_ctls, c_buf)
      if(c_buf%error_file) return
      call sel_read_maps_ctl_array(id_control, hd_zRMS_rendering,       &
     &                             zm_ctls%zRMS_map_ctls, c_buf)
      if(c_buf%error_file) return
!
      end subroutine read_dynamo_viz_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine write_dynamo_viz_control(id_control, zm_ctls, c_buf)
!
      use t_read_control_elements
      use write_control_elements
      use skip_comment_f
      use ctl_array_sections_IO_wrap
      use ctl_array_maps_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(zm_ctls%flag_zm_viz_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(id_control, c_buf%level,   &
     &                                       zm_ctls%block_name)
      call write_crustal_filtering_ctl(id_control,                      &
     &    zm_ctls%crust_filter_ctl, c_buf%level)
!
      call sel_write_single_section_ctl(id_control, hd_zm_section,      &
     &                                  zm_ctls%zm_psf_ctls, c_buf)
      call sel_write_single_section_ctl(id_control, hd_zRMS_section,    &
     &                                  zm_ctls%zRMS_psf_ctls, c_buf)
!
      call sel_write_maps_ctl_array(id_control, hd_zm_rendering,        &
     &                              zm_ctls%zm_map_ctls, c_buf)
      call sel_write_maps_ctl_array(id_control, hd_zRMS_rendering,      &
     &                              zm_ctls%zRMS_map_ctls, c_buf)
      c_buf%level =  write_end_flag_for_ctl(id_control, c_buf%level,    &
     &                                      zm_ctls%block_name)
!
      end subroutine write_dynamo_viz_control
!
!   --------------------------------------------------------------------
!
      subroutine init_dynamo_viz_control(hd_block, zm_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!
!
      zm_ctls%block_name = trim(hd_block)
      call init_crustal_filtering_ctl(hd_crustal_filtering,             &
     &                                zm_ctls%crust_filter_ctl)
      call init_psf_ctls_labels(hd_zm_section,   zm_ctls%zm_psf_ctls)
      call init_psf_ctls_labels(hd_zRMS_section,                        &
     &                          zm_ctls%zRMS_psf_ctls)
      call init_map_ctls_labels(hd_zm_rendering, zm_ctls%zm_map_ctls)
      call init_map_ctls_labels(hd_zRMS_rendering,                      &
     &                          zm_ctls%zRMS_map_ctls)
!
      end subroutine init_dynamo_viz_control
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_dynamo_viz_control(zm_ctls)
!
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!
!
      call reset_crustal_filtering_ctl(zm_ctls%crust_filter_ctl)
      call dealloc_psf_ctl_stract(zm_ctls%zm_psf_ctls)
      call dealloc_psf_ctl_stract(zm_ctls%zRMS_psf_ctls)
      call dealloc_map_ctl_stract(zm_ctls%zm_map_ctls)
      call dealloc_map_ctl_stract(zm_ctls%zRMS_map_ctls)
!
      end subroutine dealloc_dynamo_viz_control
!
!   --------------------------------------------------------------------
!
      end module t_control_data_dynamo_vizs
