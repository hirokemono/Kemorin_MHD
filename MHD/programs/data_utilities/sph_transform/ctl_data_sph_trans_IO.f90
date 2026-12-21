!>@file   ctl_data_sph_trans_IO.f90
!!@brief  module ctl_data_sph_trans_IO
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for visualization controls
!!
!!@verbatim
!!      subroutine read_control_data_sph_trans(spt_ctl, c_buf)
!!        type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!      subroutine write_control_data_sph_trans(spt_ctl, c_buf)
!!        type(spherical_transform_util_ctl), intent(in) :: spt_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!      subroutine dealloc_sph_trans_control_data(spt_ctl)
!!        type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!!@endverbatim
!
      module ctl_data_sph_trans_IO
!
      use m_precision
      use m_machine_parameter
      use t_ctl_data_4_sph_trans
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_4_fields
      use t_ctl_data_4_time_steps
      use t_ctl_data_gen_sph_shell
      use t_control_data_vizs
      use t_control_array_integer
      use t_control_array_character
      use skip_comment_f
!
      implicit  none
!
!   Top level
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_ctl = 'spherical_transform'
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
      character(len=kchara), parameter, private                         &
     &                    :: hd_phys_values =  'phys_values_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_time_step = 'time_step_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_shell = 'spherical_shell_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_viz_control = 'visual_control'
!
      private :: read_sph_trans_control_data
      private :: write_sph_trans_control_data
!
      private :: read_sph_transfer_model_ctl
      private :: write_sph_transfer_model_ctl
      private :: reset_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_data_sph_trans(spt_ctl, c_buf)
!
      use viz4_step_ctls_to_time_ctl
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file = c_buf%file_name)
      do
        call load_one_line_from_control(c_buf%id_file,                  &
     &                                  hd_sph_trans_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_sph_trans_control_data(hd_sph_trans_ctl,              &
     &                                   spt_ctl, c_buf)
        if(c_buf%error_file) return
        if(spt_ctl%i_sph_trans_ctl .gt. 0) exit
      end do
      close(c_buf%id_file)
!
      c_buf%level = c_buf%level - 1
      if(c_buf%iend .gt. 0) return
!
      call s_viz4_step_ctls_to_time_ctl(spt_ctl%viz4_ctls,              &
     &                                 spt_ctl%t_ctl)
      call add_fields_viz4_to_fld_ctl(spt_ctl%viz4_ctls,                &
     &                                spt_ctl%fld_ctl%field_ctl)
!
      end subroutine read_control_data_sph_trans
!
! -----------------------------------------------------------------------
!
      subroutine write_control_data_sph_trans(spt_ctl, c_buf)
!
      use delete_data_files
!
      type(spherical_transform_util_ctl), intent(in) :: spt_ctl
!
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      c_buf%level = c_buf%level + 1
      write(*,*) 'Write control file: ', trim(c_buf%file_name)
      open (c_buf%id_file, file = c_buf%file_name)
      call write_sph_trans_control_data(hd_sph_trans_ctl,               &
     &                                  spt_ctl, c_buf)
      close(c_buf%id_file)
      c_buf%level = c_buf%level - 1
!
      end subroutine write_control_data_sph_trans
!
! -----------------------------------------------------------------------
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
      if(spt_ctl%i_sph_trans_ctl .gt. 0) return
      call init_platforms_labels(hd_platform, spt_ctl%plt)
      call init_platforms_labels(hd_org_data, spt_ctl%org_plt)
      call init_parallel_shell_ctl_label(hd_sph_shell,                  &
     &                                   spt_ctl%psph_ctl)
      call init_FEM_mesh_ctl_label(hd_FEM_mesh, spt_ctl%Fmesh_ctl)
      call init_viz4_ctl_label(hd_viz_control, spt_ctl%viz4_ctls)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_sph_trans_control_items(spt_ctl, c_buf)
        if(c_buf%error_file) return
      end do
      spt_ctl%i_sph_trans_ctl = 1
!
      end subroutine read_sph_trans_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_trans_control_items(spt_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_four_vizs_IO
      use ctl_data_gen_sph_IO_wrap
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(c_buf%id_file, hd_platform,           &
     &                            spt_ctl%plt, c_buf)
      call read_control_platforms(c_buf%id_file, hd_org_data,           &
     &                            spt_ctl%org_plt, c_buf)
      call read_FEM_mesh_control(c_buf%id_file, hd_FEM_mesh,            &
     &                           spt_ctl%Fmesh_ctl, c_buf)
!
      call sel_read_ctl_block_sph_grids(hd_sph_shell,                   &
     &                                  spt_ctl%fname_psph,             &
     &                                  spt_ctl%psph_ctl, c_buf)
      if(c_buf%error_file) return
!
      call read_sph_transfer_model_ctl                                  &
     &   (c_buf%id_file, hd_sph_trans_model, spt_ctl, c_buf)
      call read_sph_trans_params_ctl                                    &
     &   (c_buf%id_file, hd_sph_trans_params, spt_ctl, c_buf)
!
      call s_read_viz4_controls(hd_viz_control,                         &
     &                          spt_ctl%viz4_ctls, c_buf)
      if(c_buf%error_file) return
!
      end subroutine read_sph_trans_control_items
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_trans_control_data(hd_block, spt_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_four_vizs_IO
      use ctl_data_gen_sph_IO_wrap
      use write_control_elements
!
      character(len=kchara), intent(in) :: hd_block
      type(spherical_transform_util_ctl), intent(in) :: spt_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spt_ctl%i_sph_trans_ctl .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       hd_block)
!
      call write_control_platforms(c_buf%id_file, hd_platform,          &
     &                             spt_ctl%plt, c_buf%level)
      call write_control_platforms(c_buf%id_file, hd_org_data,          &
     &                             spt_ctl%org_plt, c_buf%level)
      call write_FEM_mesh_control(c_buf%id_file, spt_ctl%Fmesh_ctl,     &
     &                            c_buf%level)
!
      call sel_write_ctl_block_sph_grids(hd_sph_shell,                  &
     &                                   spt_ctl%fname_psph,            &
     &                                   spt_ctl%psph_ctl, c_buf)
!
      call write_sph_transfer_model_ctl(hd_sph_trans_model,             &
     &                                  spt_ctl, c_buf)
      call write_sph_trans_params_ctl(c_buf%id_file,                    &
     &    hd_sph_trans_params, spt_ctl, c_buf%level)
!
      call write_viz4_controls(spt_ctl%viz4_ctls, c_buf)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      hd_block)
!
      end subroutine write_sph_trans_control_data
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_sph_trans_control_data(spt_ctl)
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!
!
      call reset_sph_trans_model_ctl(spt_ctl)
      call reset_sph_trans_params_ctl(spt_ctl)
!
      call reset_control_platforms(spt_ctl%plt)
      call reset_control_platforms(spt_ctl%org_plt)
      call reset_FEM_mesh_control(spt_ctl%Fmesh_ctl)
!
      spt_ctl%i_sph_trans_ctl = 0
!
      end subroutine dealloc_sph_trans_control_data
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_sph_transfer_model_ctl                            &
     &         (id_control, hd_block, spt_ctl, c_buf)
!
      use ctl_data_4_time_steps_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spt_ctl%i_sph_trans_model .gt. 0) return
      call init_ctl_time_step_label(hd_time_step, spt_ctl%t_ctl)
      call init_phys_data_ctl_label(hd_phys_values, spt_ctl%fld_ctl)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_phys_data_control                                     &
     &     (id_control, hd_phys_values, spt_ctl%fld_ctl, c_buf)
        call read_control_time_step_data(hd_time_step,                  &
     &                                   spt_ctl%t_ctl, c_buf)
      end do
      spt_ctl%i_sph_trans_model = 1
!
      end subroutine read_sph_transfer_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_transfer_model_ctl(hd_block, spt_ctl, c_buf)
!
      use ctl_data_4_time_steps_IO
      use write_control_elements
!
      character(len=kchara), intent(in) :: hd_block
      type(spherical_transform_util_ctl), intent(in) :: spt_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(spt_ctl%i_sph_trans_model .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,             &
     &                                       c_buf%level, hd_block)
      call write_phys_data_control(c_buf%id_file,                       &
     &                             spt_ctl%fld_ctl, c_buf%level)
      call write_control_time_step_data(c_buf%id_file,                  &
     &                                  spt_ctl%t_ctl, c_buf%level)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file,              &
     &                                      c_buf%level, hd_block)
!
      end subroutine write_sph_transfer_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine reset_sph_trans_model_ctl(spt_ctl)
!
      type(spherical_transform_util_ctl), intent(inout) :: spt_ctl
!
!
      call dealloc_phys_control(spt_ctl%fld_ctl)
!
      spt_ctl%i_sph_trans_model = 0
!
      end subroutine reset_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      end module ctl_data_sph_trans_IO
