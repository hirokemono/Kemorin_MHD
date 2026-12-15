!
!      module t_ctl_data_mesh_test
!
!      Written by H. Matsui on July, 2006
!      Mmodified by H. Matsui on June, 2007
!
!!      subroutine read_control_4_mesh_test(ctl_file_name, mesh_tctl)
!!        character(len = kchara), intent(in) :: ctl_file_name
!!        type(mesh_test_control), intent(inout) :: mesh_tctl
!!
!!   --------------------------------------------------------------------
!!    Example of control block
!!
!!  begin mesh_test
!!    begin data_files_def
!!      num_smp_ctl            1
!!      mesh_file_prefix         'mesh/in'
!!    end data_files_def
!!    begin FEM_mesh_ctl
!!      FEM_surface_output_switch      'NO'
!!      FEM_viewer_mesh_output_switch  'NO'
!!    end FEM_mesh_ctl
!!  end  mesh_test
!!
!!    -------------------------------------------------------------------
!
      module t_ctl_data_mesh_test
!
      use m_precision
      use m_machine_parameter
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
!
      implicit  none
!
      integer(kind = kint), parameter :: mtest_ctl_file_code = 11
!
      type mesh_test_control
!>        Block name
        character(len=kchara) :: block_name = 'mesh_test'
!
!>        Structure for file settings
        type(platform_data_control) :: plt
!>        Structure of mesh IO controls and sleeve informations
        type(FEM_mesh_control) :: Fmesh_ctl
!
        integer(kind = kint), private :: i_mesh_test_ctl = 0
      end type mesh_test_control
!
!     Top level
!
      character(len=kchara), parameter, private                         &
     &         :: hd_mesh_test_ctl = 'mesh_test'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_FEM_mesh = 'FEM_mesh_ctl'
!
      private :: read_test_mesh_ctl_data
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine read_control_4_mesh_test(ctl_file_name, mesh_tctl)
!
      use calypso_mpi
      use skip_comment_f
      use bcast_4_platform_ctl
      use t_read_control_elements
      use m_error_IDs
!
      character(len = kchara), intent(in) :: ctl_file_name
      type(mesh_test_control), intent(inout) :: mesh_tctl
!
      type(buffer_for_control) :: c_buf1
!
!
      if(my_rank .eq. 0) then
!
        call init_buffer_for_control                                    &
     &     (mtest_ctl_file_code, ctl_file_name, izero, c_buf1)
        open(c_buf1%id_file, file=c_buf1%file_name, status='old')
!
        do
          call load_one_line_from_control(c_buf1%id_file,               &
     &                                    hd_mesh_test_ctl, c_buf1)
          if(c_buf1%iend .gt. 0) exit
!
          call read_test_mesh_ctl_data                                  &
     &       (c_buf1%id_file, hd_mesh_test_ctl, mesh_tctl, c_buf1)
          if(mesh_tctl%i_mesh_test_ctl .gt. 0) exit
        end do
        close(c_buf1%id_file)
!
        if(c_buf1%iend .gt. 0) then
          write(e_message, '(2a)') 'Broken ', trim(c_buf1%file_name)
          call calypso_MPI_abort(ierr_file, e_message)
        end if
      end if
!
      call bcast_ctl_data_4_platform(mesh_tctl%plt)
      call bcast_FEM_mesh_control(mesh_tctl%Fmesh_ctl)
!
!
      end subroutine read_control_4_mesh_test
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine read_test_mesh_ctl_data                                &
     &         (id_control, hd_block, mesh_tctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_platforms_IO
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(mesh_test_control), intent(inout) :: mesh_tctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(mesh_tctl%i_mesh_test_ctl .gt. 0) return
      mesh_tctl%block_name = hd_block
      call init_platforms_labels(hd_platform, mesh_tctl%plt)
      call init_FEM_mesh_ctl_label(hd_FEM_mesh, mesh_tctl%Fmesh_ctl)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_platforms                                     &
     &     (id_control, hd_platform, mesh_tctl%plt, c_buf)
        call read_FEM_mesh_control                                      &
     &     (id_control, hd_FEM_mesh, mesh_tctl%Fmesh_ctl, c_buf)
      end do
      mesh_tctl%i_mesh_test_ctl = 1
!
      end subroutine read_test_mesh_ctl_data
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_mesh_test
