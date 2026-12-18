!>@file   t_ctl_data_SGS_MHD.f90
!!@brief  module t_ctl_data_SGS_MHD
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
!!      subroutine dealloc_SGS_SPH_MHD_add_ctl(sMHD_add_ctl)
!!      subroutine read_control_4_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl,    &
!!     &                                      c_buf)
!!      subroutine init_sph_sgs_mhd_ctl_label(hd_block, MHD_ctl,        &
!!     &                                      sMHD_add_ctl)
!!      subroutine read_control_file_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl, &
!!     &                                         c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(mhd_simulation_control), intent(inout) :: MHD_ctl
!!        type(SGS_SPH_MHD_addition_ctl), intent(inout) :: sMHD_add_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!
!!      subroutine write_control_file_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl,&
!!     &                                          c_buf)
!!      subroutine write_sph_sgs_mhd_control_data(MHD_ctl, sMHD_add_ctl,&
!!     &                                          c_buf)
!!        type(mhd_simulation_control), intent(in) ::  MHD_ctl
!!        type(SGS_SPH_MHD_addition_ctl), intent(in) :: sMHD_add_ctl
!!        type(buffer_for_control), intent(inout) ::   c_buf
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
      module t_ctl_data_SGS_MHD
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
!>      Structure of the all data of program
      type SGS_SPH_MHD_addition_ctl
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
!>        Cnotrol file name for zonal mean controls
        character(len = kchara) :: zm_viz_ctl_file
!>        Control data of visualizations for MHD dynamo model
        type(sph_dynamo_viz_controls) :: zm_ctls
!
!>        Access flag
        logical :: flag_sgs_mhd_add = .FALSE.
      end type SGS_SPH_MHD_addition_ctl

!>      Control file name
      character(len=kchara), parameter, private                         &
     &                                 :: hd_mhd_ctl = 'MHD_control'
!
      private :: read_sph_mhd_control_data
!
! ----------------------------------------------------------------------
!
      contains
!
! ----------------------------------------------------------------------
!
      subroutine dealloc_SGS_SPH_MHD_add_ctl(sMHD_add_ctl)
!
      type(SGS_SPH_MHD_addition_ctl), intent(inout) :: sMHD_add_ctl
!
      call dealloc_sgs_ctl(sMHD_add_ctl%sgs_ctl)
      call dealloc_tracer_controls(sMHD_add_ctl%tracer_ctls)
      call dealloc_viz_controls(sMHD_add_ctl%viz_ctls)
      call dealloc_dynamo_viz_control(sMHD_add_ctl%zm_ctls)
!
      end subroutine dealloc_SGS_SPH_MHD_add_ctl
!
! ----------------------------------------------------------------------
!
      subroutine read_control_4_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl,      &
     &                                      c_buf)
!
      use t_ctl_data_SPH_MHD_control
      use viz_step_ctls_to_time_ctl
      use ctl_data_SGS_SPH_MHD_IO
!
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(SGS_SPH_MHD_addition_ctl), intent(inout) :: sMHD_add_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call init_sph_sgs_mhd_ctl_label(hd_mhd_ctl,                       &
     &                                MHD_ctl, sMHD_add_ctl)
      call read_control_file_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl, c_buf)
      if(c_buf%error_file) return
      if(c_buf%iend .gt. 0) return
!
      call s_viz_step_ctls_to_time_ctl(sMHD_add_ctl%viz_ctls,           &
     &                                 MHD_ctl%smctl_ctl%tctl)
      call tracer_step_ctls_to_time_ctl(sMHD_add_ctl%tracer_ctls,       &
     &                                  MHD_ctl%smctl_ctl%tctl)
!
      call add_fields_4_vizs_to_fld_ctl(sMHD_add_ctl%viz_ctls,          &
     &                            MHD_ctl%model_ctl%fld_ctl%field_ctl)
      call add_flds_4_tracers_to_fld_ctl(sMHD_add_ctl%tracer_ctls,      &
     &                             MHD_ctl%model_ctl%fld_ctl%field_ctl)
!
      end subroutine read_control_4_sph_SGS_MHD
!
! ----------------------------------------------------------------------
! ----------------------------------------------------------------------
!
      subroutine init_sph_sgs_mhd_ctl_label(hd_block, MHD_ctl,          &
     &                                      sMHD_add_ctl)
!
      use t_ctl_data_SPH_MHD_control
      use ctl_data_SGS_SPH_MHD_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(mhd_simulation_control), intent(inout) ::  MHD_ctl
      type(SGS_SPH_MHD_addition_ctl), intent(inout) :: sMHD_add_ctl
!
!
      MHD_ctl%block_name =      trim(hd_block)
      sMHD_add_ctl%block_name = trim(hd_block)
      call init_sph_mhd_base_ctl_items(hd_block,                        &
     &                                 MHD_ctl, sMHD_add_ctl%sgs_ctl)
      call init_sph_mhd_added_ctl_items(sMHD_add_ctl%tracer_ctls,       &
     &                                  sMHD_add_ctl%viz_ctls,          &
     &                                  sMHD_add_ctl%zm_ctls)
!
      end subroutine init_sph_sgs_mhd_ctl_label
!
!   --------------------------------------------------------------------
!
      subroutine read_control_file_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl,   &
     &                                         c_buf)
!
      use t_ctl_data_SPH_MHD_control
      use viz_step_ctls_to_time_ctl
      use ctl_data_SGS_SPH_MHD_IO
!
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(SGS_SPH_MHD_addition_ctl), intent(inout) :: sMHD_add_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file = c_buf%file_name, status='old' )
!
      do
        call load_one_line_from_control(c_buf%id_file,                  &
     &                                  hd_mhd_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_sph_mhd_control_data                                  &
     &     (hd_mhd_ctl, MHD_ctl, sMHD_add_ctl, c_buf)
        if(c_buf%error_file) return
        if(MHD_ctl%flag_sph_mhd_ctl) exit
      end do
      close(c_buf%id_file)
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_file_sph_SGS_MHD
!
! ----------------------------------------------------------------------
!
      subroutine write_control_file_sph_SGS_MHD(MHD_ctl, sMHD_add_ctl,  &
     &                                          c_buf)
!
      use delete_data_files
!
      type(mhd_simulation_control), intent(in) ::  MHD_ctl
      type(SGS_SPH_MHD_addition_ctl), intent(in) :: sMHD_add_ctl
!
      type(buffer_for_control), intent(inout) ::   c_buf
!
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      write(*,*) 'Write MHD control file: ', trim(c_buf%file_name)
      open(c_buf%id_file, file = c_buf%file_name)
      call write_sph_sgs_mhd_control_data(MHD_ctl, sMHD_add_ctl, c_buf)
      close(c_buf%id_file)
!
      end subroutine write_control_file_sph_SGS_MHD
!
! ----------------------------------------------------------------------
! ----------------------------------------------------------------------
!
      subroutine read_sph_mhd_control_data                              &
     &         (hd_block, MHD_ctl, sMHD_add_ctl, c_buf)
!
      use t_ctl_data_SPH_MHD_control
      use ctl_data_SGS_SPH_MHD_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(mhd_simulation_control), intent(inout) ::  MHD_ctl
      type(SGS_SPH_MHD_addition_ctl), intent(inout) :: sMHD_add_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(MHD_ctl%flag_sph_mhd_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
       call read_sph_mhd_base_ctl_items(MHD_ctl, sMHD_add_ctl%sgs_ctl,  &
     &                                  c_buf)
        if(c_buf%error_file) return
!
        call read_sph_mhd_added_ctl_items                               &
     &     (sMHD_add_ctl%tracer_ctls, sMHD_add_ctl%viz_ctls,            &
     &      sMHD_add_ctl%zm_viz_ctl_file, sMHD_add_ctl%zm_ctls, c_buf)
        if(c_buf%error_file) return
      end do
      MHD_ctl%flag_sph_mhd_ctl =      .TRUE.
      sMHD_add_ctl%flag_sgs_mhd_add = .TRUE.
!
      end subroutine read_sph_mhd_control_data
!
!   --------------------------------------------------------------------
!
      subroutine write_sph_sgs_mhd_control_data(MHD_ctl, sMHD_add_ctl,  &
     &                                          c_buf)
!
      use t_ctl_data_SPH_MHD_control
      use write_control_elements
      use ctl_data_SGS_SPH_MHD_IO
!
      type(mhd_simulation_control), intent(in) ::  MHD_ctl
      type(SGS_SPH_MHD_addition_ctl), intent(in) :: sMHD_add_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(MHD_ctl%flag_sph_mhd_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,             &
     &                                 c_buf%level, MHD_ctl%block_name)
      call write_sph_mhd_base_ctl_items(MHD_ctl, sMHD_add_ctl%sgs_ctl,  &
     &                                  c_buf)
      call write_sph_mhd_added_ctl_items                                &
     &   (sMHD_add_ctl%tracer_ctls, sMHD_add_ctl%viz_ctls,              &
     &    sMHD_add_ctl%zm_viz_ctl_file, sMHD_add_ctl%zm_ctls, c_buf)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file,              &
     &                                c_buf%level, MHD_ctl%block_name)
!
      end subroutine write_sph_sgs_mhd_control_data
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_SGS_MHD
