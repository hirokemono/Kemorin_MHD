!>@file   t_ctl_data_FEM_MHD.f90
!!@brief  module t_ctl_data_FEM_MHD
!!
!!@author H. Matsui
!>@brief   Control read routine
!!@date   programmed by H.Matsui and H.Okuda
!!@n                                    on July 2000 (ver 1.1)
!!@n        Modified by H. Matsui on July, 2006
!!@n        Modified by H. Matsui on May, 2007
!!@n        Modified by H. Matsui on Oct., 2007
!!@n        Modified by H. Matsui on Oct., 2012
!!
!!@verbatim
!!      subroutine dealloc_SGS_FEM_MHD_add_ctl(fMHD_add_ctl)
!!      subroutine read_control_file_FEM_MHD(FEM_MHD_ctl, fMHD_add_ctl, &
!!     &                                     c_buf)
!!        type(fem_mhd_control), intent(inout) :: FEM_MHD_ctl
!!        type(SGS_FEM_MHD_addition_ctl), intent(inout) :: fMHD_add_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!      subroutine write_control_file_fem_MHD(FEM_MHD_ctl, fMHD_add_ctl,&
!!     &                                      c_buf)
!!        type(fem_mhd_control), intent(in) :: FEM_MHD_ctl
!!        type(SGS_FEM_MHD_addition_ctl), intent(in) :: fMHD_add_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!
!!      subroutine dealloc_fem_mhd_ctl_data(FEM_MHD_ctl, sgs_ctl)
!!        type(fem_mhd_control), intent(inout) :: FEM_MHD_ctl
!!        type(SGS_model_control), intent(inout) :: sgs_ctl
!!@endverbatim
!
      module t_ctl_data_FEM_MHD
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_MHD_model
      use t_ctl_data_FEM_MHD_control
      use t_ctl_data_4_sph_monitor
      use t_ctl_data_node_monitor
!
      use t_ctl_data_SGS_model
      use t_control_data_tracers
      use t_control_data_vizs
!
      implicit none
!
!
      type fem_mhd_control
!>        Block name
        character(len=kchara) :: block_name = 'MHD_control'
!
!>        Structure for file settings
        type(platform_data_control) :: plt
!>        Control structure for orginal file informations
        type(platform_data_control) :: org_plt
!>        Control structure for new file informations
        type(platform_data_control) :: new_plt
!
!>        Control structure for MHD/model
        type(mhd_model_control) :: model_ctl
!>        Control structure for MHD/control
        type(fem_mhd_control_control) :: fmctl_ctl
!
!>        Structure for spectr monitoring control
        type(sph_monitor_control) :: smonitor_ctl
!>        Structure for monitoring slave list
        type(node_monitor_control) :: nmtr_ctl
!
        logical :: flag_fem_mhd_ctl = .FALSE.
      end type fem_mhd_control
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_Fmhd_ctl = 'MHD_control'
!
!>      Structure of the all data of program
      type SGS_FEM_MHD_addition_ctl
!>        Cnotrol file name for zonal mean controls
        character(len = kchara) :: block_name
!
!>        Control data of SGS model for MHD dynamo
        type(SGS_model_control) ::       sgs_ctl
!
!>        Control data of tracers in MHD dynamo
        type(tracers_control) ::         tracer_ctls
!>        Control data of visualizations
        type(visualization_controls) ::  viz_ctls
!
!>        Access flag
        logical :: flag_fem_mhd_add = .FALSE.
      end type SGS_FEM_MHD_addition_ctl
!
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_new_data = 'new_data_files_def'
      character(len=kchara), parameter, private                         &
     &      :: hd_sph_shell = 'spherical_shell_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_model =   'model'
      character(len=kchara), parameter, private                         &
     &                    :: hd_control = 'control'
      character(len=kchara), parameter, private                         &
     &                     :: hd_pick_sph = 'sph_monitor_ctl'
      character(len=kchara), parameter, private                         &
     &      :: hd_monitor_data = 'monitor_data_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_viz_control = 'visual_control'
      character(len=kchara), parameter, private                         &
     &                    :: hd_tracer_ctl = 'tracers_control'
!
      private :: read_fem_mhd_control_data, init_fem_mhd_control_label
      private :: write_fem_mhd_control_data
!
! ----------------------------------------------------------------------
!
      contains
!
! ----------------------------------------------------------------------
!
      subroutine dealloc_SGS_FEM_MHD_add_ctl(fMHD_add_ctl)
!
      type(SGS_FEM_MHD_addition_ctl), intent(inout) :: fMHD_add_ctl
!
      call dealloc_sgs_ctl(fMHD_add_ctl%sgs_ctl)
      call dealloc_tracer_controls(fMHD_add_ctl%tracer_ctls)
      call dealloc_viz_controls(fMHD_add_ctl%viz_ctls)
!
      end subroutine dealloc_SGS_FEM_MHD_add_ctl
!
! ----------------------------------------------------------------------
!
      subroutine read_control_file_FEM_MHD(FEM_MHD_ctl, fMHD_add_ctl,   &
     &                                     c_buf)
!
      use t_ctl_data_SGS_model
      use viz_step_ctls_to_time_ctl
!
      type(fem_mhd_control), intent(inout) :: FEM_MHD_ctl
      type(SGS_FEM_MHD_addition_ctl), intent(inout) :: fMHD_add_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call init_fem_mhd_control_label(hd_Fmhd_ctl,                      &
     &                                FEM_MHD_ctl, fMHD_add_ctl)
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file=c_buf%file_name, status='old' )
!
      do
        call load_one_line_from_control(c_buf%id_file,                  &
     &                                  hd_Fmhd_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_fem_mhd_control_data(hd_Fmhd_ctl, FEM_MHD_ctl,        &
     &                                 fMHD_add_ctl, c_buf)
        if(FEM_MHD_ctl%flag_fem_mhd_ctl) exit
      end do
      close(c_buf%id_file)
!
      c_buf%level = c_buf%level - 1
      if(c_buf%iend .gt. 0) return
!
      call s_viz_step_ctls_to_time_ctl                                  &
     &   (fMHD_add_ctl%viz_ctls, FEM_MHD_ctl%fmctl_ctl%tctl)
      call tracer_step_ctls_to_time_ctl(fMHD_add_ctl%tracer_ctls,       &
     &                                  FEM_MHD_ctl%fmctl_ctl%tctl)
     
      call add_fields_4_vizs_to_fld_ctl(fMHD_add_ctl%viz_ctls,          &
     &    FEM_MHD_ctl%model_ctl%fld_ctl%field_ctl)
!
      end subroutine read_control_file_FEM_MHD
!
! ----------------------------------------------------------------------
!
      subroutine write_control_file_fem_MHD(FEM_MHD_ctl, fMHD_add_ctl,  &
     &                                      c_buf)
!
      use t_ctl_data_SGS_model
      use delete_data_files
!
      type(fem_mhd_control), intent(in) :: FEM_MHD_ctl
      type(SGS_FEM_MHD_addition_ctl), intent(in) :: fMHD_add_ctl
!
     type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      write(*,*) 'Write MHD control file: ', trim(c_buf%file_name)
      open(c_buf%id_file, file=c_buf%file_name)
      call write_fem_mhd_control_data(FEM_MHD_ctl, fMHD_add_ctl, c_buf)
      close(c_buf%id_file)
!
      end subroutine write_control_file_fem_MHD
!
! ----------------------------------------------------------------------
! ----------------------------------------------------------------------
!
      subroutine read_fem_mhd_control_data(hd_block, FEM_MHD_ctl,       &
     &                                     fMHD_add_ctl, c_buf)
!
      use t_ctl_data_SGS_model
!
      use ctl_data_SGS_MHD_model_IO
      use ctl_data_platforms_IO
      use ctl_data_visualiser_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(fem_mhd_control), intent(inout) :: FEM_MHD_ctl
      type(SGS_FEM_MHD_addition_ctl), intent(inout) :: fMHD_add_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(FEM_MHD_ctl%flag_fem_mhd_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_control_platforms(c_buf%id_file, hd_platform,         &
     &                              FEM_MHD_ctl%plt, c_buf)
        call read_control_platforms(c_buf%id_file, hd_org_data,         &
     &                              FEM_MHD_ctl%org_plt, c_buf)
!
        call read_sph_sgs_mhd_model(c_buf%id_file, hd_model,            &
     &      FEM_MHD_ctl%model_ctl, fMHD_add_ctl%sgs_ctl, c_buf)
        call read_fem_mhd_control                                       &
     &     (c_buf%id_file, hd_control, FEM_MHD_ctl%fmctl_ctl, c_buf)
!
        call read_monitor_data_ctl(c_buf%id_file, hd_monitor_data,      &
     &                             FEM_MHD_ctl%nmtr_ctl, c_buf)
        call s_read_viz_controls(c_buf%id_file, hd_viz_control,         &
     &                           fMHD_add_ctl%viz_ctls, c_buf)
        if(c_buf%error_file) return
!
        call read_tracer_controls(c_buf%id_file, hd_tracer_ctl,         &
     &                            fMHD_add_ctl%tracer_ctls, c_buf)
        if(c_buf%error_file) return
      end do
      FEM_MHD_ctl%flag_fem_mhd_ctl = .TRUE.
!
      end subroutine read_fem_mhd_control_data
!
!   --------------------------------------------------------------------
!
      subroutine write_fem_mhd_control_data(FEM_MHD_ctl, fMHD_add_ctl,  &
     &                                      c_buf)
!
      use t_ctl_data_SGS_model
!
      use ctl_data_SGS_MHD_model_IO
      use ctl_data_platforms_IO
      use ctl_data_visualiser_IO
      use write_control_elements
!
      type(fem_mhd_control), intent(in) :: FEM_MHD_ctl
      type(SGS_FEM_MHD_addition_ctl), intent(in) :: fMHD_add_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(FEM_MHD_ctl%flag_fem_mhd_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       FEM_MHD_ctl%block_name)
      call write_control_platforms(c_buf%id_file, hd_platform,          &
     &                             FEM_MHD_ctl%plt, c_buf%level)
      call write_control_platforms(c_buf%id_file, hd_org_data,          &
     &                             FEM_MHD_ctl%org_plt, c_buf%level)
!
      call write_sph_sgs_mhd_model(c_buf%id_file, hd_model,             &
     &    FEM_MHD_ctl%model_ctl, fMHD_add_ctl%sgs_ctl, c_buf%level)
      call write_fem_mhd_control(c_buf%id_file, hd_control,             &
     &                           FEM_MHD_ctl%fmctl_ctl, c_buf%level)
!
      call write_monitor_data_ctl(c_buf%id_file,                        &
     &                            FEM_MHD_ctl%nmtr_ctl, c_buf%level)
      call write_viz_controls(c_buf%id_file,                            &
     &                        fMHD_add_ctl%viz_ctls, c_buf)
!
      call write_tracer_controls(c_buf%id_file,                         &
     &                           fMHD_add_ctl%tracer_ctls, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      FEM_MHD_ctl%block_name)
!
      end subroutine write_fem_mhd_control_data
!
!   --------------------------------------------------------------------
!
      subroutine init_fem_mhd_control_label(hd_block, FEM_MHD_ctl,      &
     &                                      fMHD_add_ctl)
!
      use t_ctl_data_SGS_model
      use ctl_data_SGS_MHD_model_IO
      use ctl_data_platforms_IO
      use ctl_data_visualiser_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(fem_mhd_control), intent(inout) :: FEM_MHD_ctl
      type(SGS_FEM_MHD_addition_ctl), intent(inout) :: fMHD_add_ctl
!
!
      FEM_MHD_ctl%block_name = trim(hd_block)
      call init_platforms_labels(hd_platform, FEM_MHD_ctl%plt)
      call init_platforms_labels(hd_org_data, FEM_MHD_ctl%org_plt)
      call init_fem_mhd_ctl_label(hd_control, FEM_MHD_ctl%fmctl_ctl)
      call init_monitor_data_ctl_label(hd_monitor_data,                 &
     &                                 FEM_MHD_ctl%nmtr_ctl)
!
      call init_sph_sgs_mhd_model(hd_model, FEM_MHD_ctl%model_ctl,      &
     &                            fMHD_add_ctl%sgs_ctl)
!
      call init_viz_ctl_label(hd_viz_control, fMHD_add_ctl%viz_ctls)
      call init_tracers_ctl_label(hd_tracer_ctl,                        &
     &                            fMHD_add_ctl%tracer_ctls)
!
      end subroutine init_fem_mhd_control_label
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine dealloc_fem_mhd_ctl_data(FEM_MHD_ctl, sgs_ctl)
!
      use t_ctl_data_SGS_model
!
      type(fem_mhd_control), intent(inout) :: FEM_MHD_ctl
      type(SGS_model_control), intent(inout) :: sgs_ctl
!
!
      call reset_control_platforms(FEM_MHD_ctl%plt)
      call reset_control_platforms(FEM_MHD_ctl%org_plt)
!
      call dealloc_sgs_ctl(sgs_ctl)
      call dealloc_sph_mhd_model(FEM_MHD_ctl%model_ctl)
      call dealloc_fem_mhd_control(FEM_MHD_ctl%fmctl_ctl)
!
      call dealloc_monitor_data_ctl(FEM_MHD_ctl%nmtr_ctl)
!
      FEM_MHD_ctl%flag_fem_mhd_ctl = .FALSE.
!
      end subroutine dealloc_fem_mhd_ctl_data
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_FEM_MHD
