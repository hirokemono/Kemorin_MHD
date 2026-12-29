!>@file   t_ctl_data_4_sph_utils.f90
!!@brief  module t_ctl_data_4_sph_utils
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for spectr data utilities
!!
!!@verbatim
!!      subroutine dealloc_control_data_sph_utils(spu_ctl)
!!      subroutine init_sph_utils_control_data(hd_block, spu_ctl)
!!      subroutine read_sph_utils_control_data(hd_block, spu_ctl, c_buf)
!!      subroutine read_sph_utils_ctl_items(spu_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_utils_control_data(spu_ctl, c_buf)
!!        type(spherical_spectr_data_util_ctl), intent(in) :: spu_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!@endverbatim
!
      module t_ctl_data_4_sph_utils
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_4_time_steps
      use t_ctl_data_4_sph_monitor
      use t_control_array_character
      use t_control_array_real
      use t_ctl_data_sph_util_model
      use t_ctl_data_sph_util_file
      use skip_comment_f
!
      implicit  none
!
!>      Structure of spherical shell utilities
      type spherical_spectr_data_util_ctl
        character(len=kchara) :: block_name = 'spherical_transform'
!
!>        Structure for file names
        type(platform_data_control) :: plt
!>        Structure for original file names
        type(platform_data_control) :: org_plt
!>        Structure of mesh IO controls and sleeve informations
        type(FEM_mesh_control) :: Fmesh_ctl
!
!>        Structure for time stepping control
        type(time_data_control) :: tstep_ctl
!
!>        file name for spectr monitoring  control
        character(len = kchara) :: fname_sph_monitor = 'NO_FILE'
!>        Structure for spectr monitoring control
        type(sph_monitor_control) :: smonitor_ctl
!
        type(sph_spectr_util_files_ctl) :: spu_file_c
!>        Structure of spherical shell utility models
        type(sph_spectr_util_model_ctl) :: spu_model_c
!
        logical :: flag_sph_spec_util_ctl = .FALSE.
      end type spherical_spectr_data_util_ctl
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_FEM_mesh = 'FEM_mesh_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_pick_sph = 'sph_monitor_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_model =  'model'
      character(len=kchara), parameter, private                         &
     &                    :: hd_time_step = 'time_step_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_params = 'sph_transform_ctl'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_control_data_sph_utils(spu_ctl)
!
      use ctl_data_4_time_steps_IO
!
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!
      call reset_control_platforms(spu_ctl%plt)
      call reset_control_platforms(spu_ctl%org_plt)
      call reset_FEM_mesh_control(spu_ctl%Fmesh_ctl)
!
      call reset_ctl_data_4_time_step(spu_ctl%tstep_ctl)
      call dealloc_sph_monitoring_ctl(spu_ctl%smonitor_ctl)
!
      call dealloc_sph_trans_model_ctl(spu_ctl%spu_model_c)
      call reset_ctl_data_sspec_util_files(spu_ctl%spu_file_c)
!
      spu_ctl%flag_sph_spec_util_ctl = .FALSE.
!
      end subroutine dealloc_control_data_sph_utils
!
! -----------------------------------------------------------------------
!
      subroutine init_sph_utils_control_data(hd_block, spu_ctl)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_4_time_steps_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!
!
      call init_platforms_labels(hd_platform, spu_ctl%plt)
      call init_platforms_labels(hd_org_data, spu_ctl%org_plt)
      call init_FEM_mesh_ctl_label(hd_FEM_mesh, spu_ctl%Fmesh_ctl)
      call init_sph_monitoring_labels(hd_pick_sph,                      &
     &                                spu_ctl%smonitor_ctl)
      call init_ctl_data_sspec_util_files(hd_sph_trans_params,          &
     &                                    spu_ctl%spu_file_c)
      call init_ctl_time_step_label(hd_time_step, spu_ctl%tstep_ctl)
      call init_sph_trans_model_ctl_items(hd_sph_trans_model,           &
     &                                    spu_ctl%spu_model_c)
!
      end subroutine init_sph_utils_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_utils_control_data(hd_block, spu_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spu_ctl%flag_sph_spec_util_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_sph_utils_ctl_items(spu_ctl, c_buf)
      end do
      spu_ctl%flag_sph_spec_util_ctl = .TRUE.
!
      end subroutine read_sph_utils_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_utils_ctl_items(spu_ctl, c_buf)
!
      use ctl_block_platforms_IO
      use ctl_block_sph_mntr_IO_wrap
      use ctl_block_time_steps_IO
!
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(hd_platform, spu_ctl%plt, c_buf)
      call read_control_platforms(hd_org_data, spu_ctl%org_plt, c_buf)
      call read_FEM_mesh_control(hd_FEM_mesh, spu_ctl%Fmesh_ctl, c_buf)
!
      call read_sph_trans_model_ctl(hd_sph_trans_model,                 &
     &                              spu_ctl%spu_model_c, c_buf)
      call read_control_time_step_data(hd_time_step,                    &
     &                                 spu_ctl%tstep_ctl, c_buf)
      call read_ctl_data_sspec_util_files(hd_sph_trans_params,          &
     &                                    spu_ctl%spu_file_c, c_buf)
!
      call sel_read_ctl_block_sph_monitor(hd_pick_sph,                  &
     &                                    spu_ctl%fname_sph_monitor,    &
     &                                    spu_ctl%smonitor_ctl, c_buf)
!
      end subroutine read_sph_utils_ctl_items
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_utils_control_data(spu_ctl, c_buf)
!
      use ctl_block_platforms_IO
      use ctl_block_sph_mntr_IO_wrap
      use ctl_block_time_steps_IO
      use write_control_elements
!
      type(spherical_spectr_data_util_ctl), intent(in) :: spu_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(spu_ctl%flag_sph_spec_util_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       spu_ctl%block_name)
      call write_control_platforms(spu_ctl%plt,     c_buf)
      call write_control_platforms(spu_ctl%org_plt, c_buf)
      call write_FEM_mesh_control(spu_ctl%Fmesh_ctl, c_buf)
!
      call write_sph_trans_model_ctl(spu_ctl%spu_model_c, c_buf)
      call write_control_time_step_data(spu_ctl%tstep_ctl, c_buf)
      call write_ctl_data_sspec_util_files(spu_ctl%spu_file_c, c_buf)
!
      call sel_write_ctl_block_sph_monitor(hd_pick_sph,                 &
     &                                     spu_ctl%fname_sph_monitor,   &
     &                                     spu_ctl%smonitor_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      spu_ctl%block_name)
!
      end subroutine write_sph_utils_control_data
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_4_sph_utils
