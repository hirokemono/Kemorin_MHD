!>@file   t_ctl_data_4_sph_trans.f90
!!@brief  module t_ctl_data_4_sph_trans
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for spherical harmonic transforms
!!
!!@verbatim
!!      subroutine dealloc_sph_trans_control_data(spt_ctl)
!!      subroutine init_sph_trans_control_data(hd_block, spt_ctl)
!!      subroutine read_sph_trans_control_data(hd_block, spt_ctl, c_buf)
!!      subroutine read_sph_trans_control_items(spt_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_trans_control_data(spt_ctl, c_buf)
!!        type(spherical_transform_util_ctl), intent(in) :: spt_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_4_sph_trans
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_4_fields
      use t_ctl_data_4_time_steps
      use t_ctl_data_gen_sph_shell
      use t_control_data_viz4
      use t_ctl_data_sph_trans_params
      use t_ctl_data_strns_util_mdl
      use skip_comment_f
!
      implicit  none
!
      type spherical_transform_util_ctl
        character(len = kchara) :: block_name = 'spherical_transform'
!
!>        Structure for file names
        type(platform_data_control) :: plt
!>        Structure for original file names
        type(platform_data_control) :: org_plt
!>        Structure of mesh IO controls and sleeve informations
        type(FEM_mesh_control) :: Fmesh_ctl
!
!>        File name to read spherical shell control file
        character (len = kchara) :: fname_psph = 'NO_FILE'
!>        structure of parallel spherical shell data
        type(parallel_sph_shell_control) :: psph_ctl
!
!>        Structure for field information control
        type(field_control) :: fld_ctl
!>        Structure for time stepping control
        type(time_data_control) :: t_ctl
!
!>        Structures of visualization controls
        type(vis4_controls) :: viz4_ctls
!
!>        Structures of spherical transform parameters
        type(sph_trans_util_model_ctl) :: spt_model_c
!>        Structures of spherical transform parameters
        type(sph_trans_util_params_ctl) :: spt_param_c
!
        logical :: flag_sph_trans_ctl = .FALSE.
      end type spherical_transform_util_ctl
!
!   1st level
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_model =  'model'
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_params = 'sph_transform_ctl'

      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_FEM_mesh = 'FEM_mesh_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_shell = 'spherical_shell_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_viz_control = 'visual_control'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_sph_trans_control_data(spt_ctl)
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!
!
      call reset_sph_trans_model_ctl(spt_ctl%spt_model_c)
      call reset_sph_trans_params_ctl(spt_ctl%spt_param_c)
!
      call reset_control_platforms(spt_ctl%plt)
      call reset_control_platforms(spt_ctl%org_plt)
      call reset_FEM_mesh_control(spt_ctl%Fmesh_ctl)
!
!
      spt_ctl%flag_sph_trans_ctl = .FALSE.
!
      end subroutine dealloc_sph_trans_control_data
!
! -----------------------------------------------------------------------
!
      subroutine bcast_sph_trans_control_data(spt_ctl)
!
      use calypso_mpi
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_4_field_ctl
      use bcast_4_time_step_ctl
      use bcast_4_platform_ctl
      use bcast_ctl_data_viz4
      use transfer_to_long_integers
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!
!
      call bcast_sph_trans_model_ctl(spt_ctl%spt_model_c)
      call bcast_sph_trans_params_ctl(spt_ctl%spt_param_c)
!
      call bcast_ctl_data_4_platform(spt_ctl%plt)
      call bcast_ctl_data_4_platform(spt_ctl%org_plt)
      call bcast_FEM_mesh_control(spt_ctl%Fmesh_ctl)
      call bcast_viz4_controls(spt_ctl%viz4_ctls)
!
      call calypso_mpi_bcast_one_logical(spt_ctl%flag_sph_trans_ctl, 0)
      call calypso_mpi_bcast_character                                  &
     &   (spt_ctl%fname_psph, cast_long(kchara), 0)
!
      end subroutine bcast_sph_trans_control_data
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine init_sph_trans_control_data(hd_block, spt_ctl)
!
      use ctl_data_platforms_IO
      use ctl_data_four_vizs_IO
      use ctl_data_gen_sph_IO_wrap
!
      character(len=kchara), intent(in) :: hd_block
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!
!
      call init_platforms_labels(hd_platform, spt_ctl%plt)
      call init_platforms_labels(hd_org_data, spt_ctl%org_plt)
      call init_parallel_shell_ctl_label(hd_sph_shell,                  &
     &                                   spt_ctl%psph_ctl)
      call init_FEM_mesh_ctl_label(hd_FEM_mesh, spt_ctl%Fmesh_ctl)
      call init_viz4_ctl_label(hd_viz_control, spt_ctl%viz4_ctls)
      call init_sph_trans_params_ctl(hd_block, spt_ctl%spt_param_c)
      call init_sph_transfer_model_ctl(hd_block, spt_ctl%spt_model_c)
!
      end subroutine init_sph_trans_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_trans_control_data(hd_block, spt_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_four_vizs_IO
      use ctl_data_gen_sph_IO_wrap
!
      character(len=kchara), intent(in) :: hd_block
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spt_ctl%flag_sph_trans_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_sph_trans_control_items(spt_ctl, c_buf)
        if(c_buf%error_file) return
      end do
      spt_ctl%flag_sph_trans_ctl = .TRUE.
!
      end subroutine read_sph_trans_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_trans_control_items(spt_ctl, c_buf)
!
      use ctl_block_platforms_IO
      use ctl_data_four_vizs_IO
      use ctl_data_gen_sph_IO_wrap
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(hd_platform, spt_ctl%plt, c_buf)
      call read_control_platforms(hd_org_data, spt_ctl%org_plt, c_buf)
      call read_FEM_mesh_control(hd_FEM_mesh, spt_ctl%Fmesh_ctl, c_buf)
!
      call sel_read_ctl_block_sph_grids(hd_sph_shell,                   &
     &                                  spt_ctl%fname_psph,             &
     &                                  spt_ctl%psph_ctl, c_buf)
      if(c_buf%error_file) return
!
      call read_sph_transfer_model_ctl(hd_sph_trans_model,              &
     &                                 spt_ctl%spt_model_c, c_buf)
      call read_sph_trans_params_ctl(hd_sph_trans_params,               &
     &                               spt_ctl%spt_param_c, c_buf)
!
      call s_read_viz4_controls(hd_viz_control,                         &
     &                          spt_ctl%viz4_ctls, c_buf)
      if(c_buf%error_file) return
!
      end subroutine read_sph_trans_control_items
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_trans_control_data(spt_ctl, c_buf)
!
      use ctl_block_platforms_IO
      use ctl_data_four_vizs_IO
      use ctl_data_gen_sph_IO_wrap
      use write_control_elements
!
      type(spherical_transform_util_ctl), intent(in) :: spt_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spt_ctl%flag_sph_trans_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       spt_ctl%block_name)
!
      call write_control_platforms(spt_ctl%plt,     c_buf)
      call write_control_platforms(spt_ctl%org_plt, c_buf)
!
      call write_FEM_mesh_control(spt_ctl%Fmesh_ctl, c_buf)
!
      call sel_write_ctl_block_sph_grids(hd_sph_shell,                  &
     &                                   spt_ctl%fname_psph,            &
     &                                   spt_ctl%psph_ctl, c_buf)
!
      call write_sph_transfer_model_ctl(spt_ctl%spt_model_c, c_buf)
      call write_sph_trans_params_ctl(spt_ctl%spt_param_c, c_buf)
!
      call write_viz4_controls(spt_ctl%viz4_ctls, c_buf)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      spt_ctl%block_name)
!
      end subroutine write_sph_trans_control_data
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_4_sph_trans
