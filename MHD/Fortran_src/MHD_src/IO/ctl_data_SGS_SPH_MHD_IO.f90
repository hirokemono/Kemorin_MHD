!>@file   ctl_data_SGS_SPH_MHD_IO.f90
!!@brief  module ctl_data_SGS_SPH_MHD_IO
!!
!!@author H. Matsui
!>@brief   Control read routine
!!@date   programmed by H.Matsui and H.Okuda
!!@n                                    on July 2000 (ver 1.1)
!!@n        Modified by H. Matsui on July, 2006
!!@n        Modified by H. Matsui on May, 2007
!!@n        Modified by H. Matsui on Oct., 2007
!!@n        Modified by H. Matsui on Oct., 2012
!!@n        Modified by H. Matsui on Oct., 2023
!!
!!@verbatim
!!      subroutine init_sph_mhd_base_ctl_items(hd_block,                &
!!     &                                       MHD_ctl, sgs_ctl)
!!      subroutine read_sph_mhd_base_ctl_items(MHD_ctl, sgs_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(mhd_simulation_control), intent(inout) ::  MHD_ctl
!!        type(SGS_model_control), intent(inout) ::       sgs_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_mhd_base_ctl_items(MHD_ctl, sgs_ctl, c_buf)
!!        type(mhd_simulation_control), intent(in) ::  MHD_ctl
!!        type(SGS_model_control), intent(in) ::       sgs_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine init_sph_mhd_added_ctl_items(tracer_ctls,            &
!!     &                                        viz_ctls, zm_ctls)
!!      subroutine read_sph_mhd_added_ctl_items(tracer_ctls, viz_ctls,  &
!!     &                                      zm_viz_ctl_file, zm_ctls, &
!!     &                                      c_buf)
!!        character(len = kchara), intent(inout) :: zm_viz_ctl_file
!!        type(visualization_controls), intent(inout) ::  viz_ctls
!!        type(tracers_control), intent(inout) ::         tracer_ctls
!!        type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_mhd_added_ctl_items(tracer_ctls, viz_ctls, &
!!     &                                      zm_viz_ctl_file, zm_ctls, &
!!     &                                      c_buf)
!!        character(len = kchara), intent(in) :: zm_viz_ctl_file
!!        type(visualization_controls), intent(in) ::  viz_ctls
!!        type(tracers_control), intent(in) ::         tracer_ctls
!!        type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!! ----------------------------------------------------------------------
!!
!!  begin MHD_control
!!    begin  data_files_def
!!      ...
!!    end    data_files_def
!!
!!    file   spherical_shell_ctl
!!    begin  spherical_shell_ctl
!!      ...
!!    end    spherical_shell_ctl
!!
!!    begin  model
!!      ...
!!    end    model
!!
!!    begin  control
!!      ...
!!    end    control
!!
!!    begin  sph_monitor_ctl
!!      ...
!!    end    sph_monitor_ctl
!!
!!    begin  visual_control
!!      ...
!!    end    visual_control
!!
!!    begin  dynamo_vizs_control
!!      ...
!!    end    dynamo_vizs_control
!!
!!    begin  tracers_control
!!      ...
!!    end    tracers_control
!!  end MHD_control
!!
!! ----------------------------------------------------------------------
!!@endverbatim
!
      module ctl_data_SGS_SPH_MHD_IO
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_MHD
      use t_ctl_data_4_platforms
      use t_ctl_data_MHD_model
      use t_ctl_data_SPH_MHD_control
      use t_ctl_data_4_sph_monitor
      use t_ctl_data_node_monitor
      use t_ctl_data_gen_sph_shell
!
      use t_ctl_data_SGS_model
      use t_control_data_vizs
      use t_control_data_dynamo_vizs
      use t_control_data_tracers
!
      implicit none
!
!   2nd level for MHD
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_new_data = 'new_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_shell = 'spherical_shell_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_model =   'model'
      character(len=kchara), parameter, private                         &
     &                    :: hd_control = 'control'
      character(len=kchara), parameter, private                         &
     &                    :: hd_pick_sph = 'sph_monitor_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_monitor_data = 'monitor_data_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_viz_ctl = 'visual_control'
      character(len=kchara), parameter, private                         &
     &                    :: hd_dynamo_viz_ctl = 'dynamo_vizs_control'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_tracer_ctl = 'tracers_control'
!
!>      Here is the old label
      character(len=kchara), parameter, private                         &
     &                    :: hd_zm_viz_ctl = 'zonal_mean_control'
!
! ----------------------------------------------------------------------
!
      contains
!
! ----------------------------------------------------------------------
!
      subroutine init_sph_mhd_base_ctl_items(hd_block,                  &
     &                                       MHD_ctl, sgs_ctl)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_SGS_MHD_model_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(mhd_simulation_control), intent(inout) ::  MHD_ctl
      type(SGS_model_control), intent(inout) ::       sgs_ctl
!
!
      call init_platforms_labels(hd_platform, MHD_ctl%plt)
      call init_platforms_labels(hd_org_data, MHD_ctl%org_plt)
      call init_platforms_labels(hd_new_data, MHD_ctl%new_plt)
      call init_parallel_shell_ctl_label(hd_sph_shell,                  &
     &                                   MHD_ctl%psph_ctl)
      call init_sph_sgs_mhd_model(hd_model, MHD_ctl%model_ctl, sgs_ctl)
      call init_sph_mhd_control_label(hd_control, MHD_ctl%smctl_ctl)
      call init_sph_monitoring_labels(hd_pick_sph,                      &
     &                                MHD_ctl%smonitor_ctl)
      call init_monitor_data_ctl_label(hd_monitor_data,                 &
     &                                 MHD_ctl%nmtr_ctl)
!
      end subroutine init_sph_mhd_base_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine read_sph_mhd_base_ctl_items(MHD_ctl, sgs_ctl, c_buf)
!
      use ctl_data_gen_sph_IO_wrap
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_SGS_MHD_model_IO
      use ctl_data_visualiser_IO
      use ctl_block_dynamo_vizs_IO
!
!
      type(mhd_simulation_control), intent(inout) ::  MHD_ctl
      type(SGS_model_control), intent(inout) ::       sgs_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(c_buf%id_file, hd_platform,           &
     &                            MHD_ctl%plt, c_buf)
      call read_control_platforms(c_buf%id_file, hd_org_data,           &
     &                            MHD_ctl%org_plt, c_buf)
      call read_control_platforms(c_buf%id_file, hd_new_data,           &
     &                            MHD_ctl%new_plt, c_buf)
!
      call sel_read_ctl_block_sph_grids(c_buf%id_file, hd_sph_shell,    &
     &    MHD_ctl%fname_psph, MHD_ctl%psph_ctl, c_buf)
      if(c_buf%error_file) return
!
      call read_sph_sgs_mhd_model(c_buf%id_file, hd_model,              &
     &                            MHD_ctl%model_ctl, sgs_ctl, c_buf)
      call read_sph_mhd_control(c_buf%id_file, hd_control,              &
     &                          MHD_ctl%smctl_ctl, c_buf)
!
      call read_monitor_data_ctl(c_buf%id_file, hd_monitor_data,        &
     &                           MHD_ctl%nmtr_ctl, c_buf)
      call read_sph_monitoring_ctl(c_buf%id_file, hd_pick_sph,          &
     &                             MHD_ctl%smonitor_ctl, c_buf)
!
      end subroutine read_sph_mhd_base_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine write_sph_mhd_base_ctl_items(MHD_ctl, sgs_ctl, c_buf)
!
      use ctl_data_SGS_MHD_model_IO
      use ctl_data_gen_sph_IO_wrap
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
!
      use write_control_elements
!
      type(mhd_simulation_control), intent(in) ::  MHD_ctl
      type(SGS_model_control), intent(in) ::       sgs_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_control_platforms(c_buf%id_file, hd_platform,          &
     &                             MHD_ctl%plt, c_buf%level)
      call write_control_platforms(c_buf%id_file, hd_org_data,          &
     &                             MHD_ctl%org_plt, c_buf%level)
      call write_control_platforms(c_buf%id_file, hd_new_data,          &
     &                             MHD_ctl%new_plt, c_buf%level)
!
      call sel_write_ctl_block_sph_grids(c_buf%id_file, hd_sph_shell,   &
     &    MHD_ctl%fname_psph, MHD_ctl%psph_ctl, c_buf)
!
      call write_sph_sgs_mhd_model(c_buf%id_file, hd_model,             &
     &    MHD_ctl%model_ctl, sgs_ctl, c_buf%level)
      call write_sph_mhd_control(c_buf%id_file, MHD_ctl%smctl_ctl,      &
     &                           c_buf%level)
!
      call write_monitor_data_ctl(c_buf%id_file, MHD_ctl%nmtr_ctl,      &
     &                            c_buf%level)
      call write_sph_monitoring_ctl(c_buf%id_file,                      &
     &                              MHD_ctl%smonitor_ctl, c_buf%level)
!
!
      end subroutine write_sph_mhd_base_ctl_items
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine init_sph_mhd_added_ctl_items(tracer_ctls,              &
     &                                        viz_ctls, zm_ctls)
!
      use ctl_data_SGS_MHD_model_IO
      use ctl_data_visualiser_IO
!
      type(tracers_control), intent(inout) ::         tracer_ctls
      type(visualization_controls), intent(inout) ::  viz_ctls
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!
!
      call init_dynamo_viz_control(hd_dynamo_viz_ctl, zm_ctls)
      call init_viz_ctl_label(hd_viz_ctl, viz_ctls)
      call init_tracers_ctl_label(hd_tracer_ctl, tracer_ctls)
!
      end subroutine init_sph_mhd_added_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine read_sph_mhd_added_ctl_items(tracer_ctls, viz_ctls,    &
     &                                      zm_viz_ctl_file, zm_ctls,   &
     &                                      c_buf)
!
      use ctl_data_visualiser_IO
      use ctl_block_dynamo_vizs_IO
!
      character(len = kchara), intent(inout) :: zm_viz_ctl_file
      type(tracers_control), intent(inout) ::         tracer_ctls
      type(visualization_controls), intent(inout) ::  viz_ctls
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call s_read_viz_controls(c_buf%id_file, hd_viz_ctl,               &
     &                         viz_ctls, c_buf)
      if(c_buf%error_file) return
!
      call read_tracer_controls(c_buf%id_file, hd_tracer_ctl,           &
     &                          tracer_ctls, c_buf)
      if(c_buf%error_file) return
!
      call sel_read_ctl_block_dynamo_vizs                               &
     &   (c_buf%id_file, hd_dynamo_viz_ctl,                             &
     &    zm_viz_ctl_file, zm_ctls, c_buf)
      if(c_buf%error_file) return
!
! -----   Deprecated  ---------
      call sel_read_ctl_block_dynamo_vizs                               &
     &   (c_buf%id_file, hd_zm_viz_ctl,                                 &
     &    zm_viz_ctl_file, zm_ctls, c_buf)
      if(c_buf%error_file) return
!
      end subroutine read_sph_mhd_added_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine write_sph_mhd_added_ctl_items(tracer_ctls, viz_ctls,   &
     &                                      zm_viz_ctl_file, zm_ctls,   &
     &                                      c_buf)
!
      use ctl_data_visualiser_IO
      use ctl_block_dynamo_vizs_IO
!
      use write_control_elements
!
      character(len = kchara), intent(in) :: zm_viz_ctl_file
      type(tracers_control), intent(in) ::         tracer_ctls
      type(visualization_controls), intent(in) ::  viz_ctls
      type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_viz_controls(c_buf%id_file, viz_ctls, c_buf)
      call write_tracer_controls(c_buf%id_file, tracer_ctls, c_buf)
      call sel_write_ctl_block_dynamo_vizs                              &
     &   (c_buf%id_file, hd_dynamo_viz_ctl,                             &
     &    zm_viz_ctl_file, zm_ctls, c_buf)
!
      end subroutine write_sph_mhd_added_ctl_items
!
!   --------------------------------------------------------------------
!
      end module ctl_data_SGS_SPH_MHD_IO
