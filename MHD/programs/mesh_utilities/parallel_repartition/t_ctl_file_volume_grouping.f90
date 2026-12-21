!>@file   t_ctl_file_volume_grouping.f90
!!@brief  module t_ctl_file_volume_grouping
!!
!!@author H. Matsui
!!@date Programmed on Oct., 2020
!
!>@brief  Make grouping with respect to volume
!!
!!@verbatim
!!      subroutine read_ctl_file_new_partition(file_name,                 &
!!     &                                       part_tctl, c_buf)
!!      subroutine write_ctl_file_new_partition(file_name, part_tctl)
!!      subroutine dealloc_control_new_partition(part_tctl)
!!        character(len=kchara), intent(in) :: file_name
!!        type(new_patition_test_control), intent(inout) :: part_tctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!
!!   --------------------------------------------------------------------
!!    Example of control block
!!
!!  begin mesh_test
!!    begin data_files_def
!!      num_subdomain_ctl    96
!!      mesh_file_prefix         'mesh/in'
!!      mesh_file_fmt_ctl    'merged_bin'
!!    end data_files_def
!!
!!    begin viz_repartition_ctl
!!      ...
!!    end viz_repartition_ctl
!!
!!    begin time_step_ctl
!!      ...
!!    end time_step_ctl
!!  end  mesh_test
!! -------------------------------------------------------------------
!!@endverbatim
      module t_ctl_file_volume_grouping
!
      use m_precision
      use m_machine_parameter
!
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_volume_repart
      use t_ctl_data_4_time_steps
!
      implicit  none
!
      type new_patition_test_control
!>        Control block name
        character(len = kchara) :: block_name = 'viz_repartition_ctl'
!
!>        Structure for file controls
        type(platform_data_control) :: plt
!
!>         File name for repartition control block
        character(len = kchara) :: fname_vol_repart_ctl = 'NO_FILE'
!>        Structure for new partitioning controls
        type(viz_repartition_ctl) :: viz_repart_c
!
!>        Structure for time stepping control
        type(time_data_control) :: t_viz_ctl
!
        integer(kind = kint) :: i_mesh_test_ctl = 0
      end type new_patition_test_control
!
!     Top level
!
      character(len=kchara), parameter, private                         &
     &         :: hd_repartition_test_ctl = 'repartition_test'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform =      'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_viz_partition = 'viz_repartition_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_time_step = 'time_step_ctl'
!
      private :: read_control_new_partition
      private :: write_control_new_partition
      private :: init_control_new_partition
      private :: read_ctl_items_new_partition
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_file_new_partition(part_tctl, c_buf)
!
      use skip_comment_f
      use bcast_4_platform_ctl
      use t_read_control_elements
!
      type(new_patition_test_control), intent(inout) :: part_tctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call init_control_new_partition(hd_repartition_test_ctl,          &
     &                                part_tctl)
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file=c_buf%file_name, status='old')
!
      do
        call load_one_line_from_control                                 &
     &     (c_buf%id_file, hd_repartition_test_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_control_new_partition(hd_repartition_test_ctl,        &
     &                                  part_tctl, c_buf)
        if(c_buf%error_file) return
        if(part_tctl%i_mesh_test_ctl .gt. 0) exit
      end do
      close(c_buf%id_file)
!
      c_buf%level = c_buf%level - 1
!
      end subroutine read_ctl_file_new_partition
!
!   --------------------------------------------------------------------
!
      subroutine write_ctl_file_new_partition(part_tctl, c_buf)
!
      use delete_data_files
!
      type(new_patition_test_control), intent(in) :: part_tctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      write(*,*) 'Write control file: ', trim(c_buf%file_name)
      open(c_buf%id_file, file=c_buf%file_name)
      call write_control_new_partition(hd_repartition_test_ctl,         &
     &                                 part_tctl, c_buf)
      close(c_buf%id_file)
!
      end subroutine write_ctl_file_new_partition
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine read_control_new_partition(hd_block, part_tctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_platforms_IO
      use ctl_data_4_time_steps_IO
      use ctl_data_viz_repart_IO_wrap
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(new_patition_test_control), intent(inout) :: part_tctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(part_tctl%i_mesh_test_ctl .gt. 0) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_ctl_items_new_partition(part_tctl, c_buf)
        if(c_buf%error_file) return
      end do
      part_tctl%i_mesh_test_ctl = 1
!
      end subroutine read_control_new_partition
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine init_control_new_partition(hd_block, part_tctl)
!
      use t_read_control_elements
      use ctl_data_platforms_IO
      use ctl_data_4_time_steps_IO
      use ctl_data_viz_repart_IO_wrap
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(new_patition_test_control), intent(inout) :: part_tctl
!
!
      part_tctl%block_name = hd_block
      call init_platforms_labels(hd_platform, part_tctl%plt)
      call init_ctl_time_step_label(hd_time_step, part_tctl%t_viz_ctl)
      call init_control_vol_repart_label(hd_viz_partition,              &
     &                                   part_tctl%viz_repart_c)
!
      end subroutine init_control_new_partition
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_items_new_partition(part_tctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_platforms_IO
      use ctl_data_4_time_steps_IO
      use ctl_data_viz_repart_IO_wrap
      use skip_comment_f
!
      type(new_patition_test_control), intent(inout) :: part_tctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(c_buf%id_file, hd_platform,           &
     &                            part_tctl%plt, c_buf)
      call read_control_time_step_data(hd_time_step,                    &
     &                                 part_tctl%t_viz_ctl, c_buf)
!
      call sel_read_ctl_file_repart(hd_viz_partition,                   &
     &                              part_tctl%fname_vol_repart_ctl,     &
     &                              part_tctl%viz_repart_c, c_buf)
!
      end subroutine read_ctl_items_new_partition
!
!   --------------------------------------------------------------------
!
      subroutine write_control_new_partition(hd_block,                  &
     &                                       part_tctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_platforms_IO
      use ctl_data_4_time_steps_IO
      use ctl_data_viz_repart_IO_wrap
      use write_control_elements
!
      character(len=kchara), intent(in) :: hd_block
!
      type(new_patition_test_control), intent(in) :: part_tctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(part_tctl%i_mesh_test_ctl .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,             &
     &                                       c_buf%level, hd_block)
      call write_control_platforms(c_buf%id_file, hd_platform,          &
     &                             part_tctl%plt, c_buf%level)
      call write_control_time_step_data(c_buf%id_file,                  &
     &                               part_tctl%t_viz_ctl, c_buf%level)
!
      call sel_write_ctl_file_repart(hd_viz_partition,                  &
     &                               part_tctl%fname_vol_repart_ctl,    &
     &                               part_tctl%viz_repart_c, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file,              &
     &                                      c_buf%level, hd_block)
!
      end subroutine write_control_new_partition
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_control_new_partition(part_tctl)
!
      type(new_patition_test_control), intent(inout) :: part_tctl
!
!
      call reset_control_platforms(part_tctl%plt)
      call dealloc_control_vol_repart(part_tctl%viz_repart_c)
!
      part_tctl%t_viz_ctl%flag_tstep_ctl = .FALSE.
      part_tctl%i_mesh_test_ctl =   0
!
      end subroutine dealloc_control_new_partition
!
!   --------------------------------------------------------------------
!
      end module t_ctl_file_volume_grouping
