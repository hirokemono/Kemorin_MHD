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
!!      subroutine read_sph_trans_control_items(spt_ctl, c_buf)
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
      call init_sph_trans_control_data(hd_sph_trans_ctl, spt_ctl)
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
        if(spt_ctl%flag_sph_trans_ctl) exit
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
      call write_sph_trans_control_data(spt_ctl, c_buf)
      close(c_buf%id_file)
      c_buf%level = c_buf%level - 1
!
      end subroutine write_control_data_sph_trans
!
! -----------------------------------------------------------------------
!
      end module ctl_data_sph_trans_IO
