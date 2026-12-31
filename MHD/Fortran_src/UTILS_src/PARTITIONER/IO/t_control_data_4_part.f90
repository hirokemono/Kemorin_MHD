!>@file   t_control_data_4_part.f90
!!@brief  module t_control_data_4_part
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2007
!
!>@brief  Control data for partitioner
!!
!!@verbatim
!!      subroutine dealloc_ctl_data_4_part(part_ctl)
!!      subroutine read_control_file_4_part(part_ctl, c_buf)
!!        type(control_data_4_partitioner), intent(inout) :: part_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!@endverbatim
!
      module t_control_data_4_part
!
      use m_precision
!
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_FEM_sleeve_size
      use t_control_array_integer
      use t_ctl_data_patrition_model
      use t_ctl_data_part_ghost
      use t_ctl_data_part_ordering
      use skip_comment_f
!
      implicit    none
!
!
      type control_data_4_partitioner
        character(len = kchara) :: block_name = 'partitioner_control'
!
!>        Structure for file names
        type(platform_data_control) :: part_plt
!>        Structure for original file names
        type(platform_data_control) :: single_plt
!
!>        Structure for FEM mesh controls
        type(FEM_mesh_control) :: part_Fmesh
!>        Number of sleeve level
        type(FEM_sleeve_control) :: Fsleeve_c
!>        Patitioning method
        type(patrition_model_control) :: part_mdl_c
!
        type(control_data_part_ghost) :: ghost_ctl
!
        type(part_ordering_control) :: p_order_c
!
        logical :: flag_part_ctl = .FALSE.
      end type control_data_4_partitioner
!
!   Top level
!
      character(len=kchara), parameter :: hd_part_ctl                   &
     &                      = 'partitioner_control'
!
!   2nd level for partitioner_control
!
      character(len=kchara), parameter                                  &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter                                  &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter                                  &
     &                    :: hd_FEM_mesh = 'FEM_mesh_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_FEM_sleeve =    'FEM_sleeve_ctl'
!
      character(len=kchara), parameter :: hd_org_f_ctl                  &
     &                      = 'original_file_ctl'
      character(len=kchara), parameter :: hd_ele_ordering_ctl           &
     &                      = 'ordering_by_ele_grp'
      character(len=kchara), parameter :: hd_decomp_ctl                 &
     &                      = 'decompose_ctl'
      character(len=kchara), parameter :: hd_part_ghost_ctl             &
     &                      = 'part_ghost_ctl'
!
!   3rd level for decompose_ctl
!
      character(len=kchara), parameter :: hd_part_method                &
     &                      = 'partitioning_method_ctl'
      character(len=kchara), parameter :: hd_sleeve_level               &
     &                      = 'sleeve_level_ctl'
!
!
      private :: read_part_control_data
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_4_part(part_ctl)
!
      type(control_data_4_partitioner), intent(inout) :: part_ctl
!
      call reset_FEM_mesh_control(part_ctl%part_Fmesh)
      call dealloc_ctl_data_4_decomp(part_ctl%part_mdl_c)
      call reset_ctl_data_4_part_ghost(part_ctl%ghost_ctl)
      call dealloc_ctl_data_4_ele_ordeirng(part_ctl%p_order_c)
!
      call dealloc_ctl_data_4_ele_ordeirng(part_ctl%p_order_c)
!
      end subroutine dealloc_ctl_data_4_part
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_control_file_4_part(part_ctl, c_buf)
!
      type(control_data_4_partitioner), intent(inout) :: part_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call init_part_control_data(hd_part_ctl, part_ctl)
      open(c_buf%id_file, file=c_buf%file_name)
!
      do
        call load_one_line_from_control(c_buf%id_file,                  &
     &                                  hd_part_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_part_control_data(hd_part_ctl, part_ctl, c_buf)
        if(part_ctl%flag_part_ctl) exit
      end do
!
      close(c_buf%id_file)
      if(c_buf%iend .gt. 0) part_ctl%flag_part_ctl = .FALSE.
!
      end subroutine read_control_file_4_part
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
       subroutine init_part_control_data(hd_block, part_ctl)
!
      use ctl_data_platforms_IO
      use ctl_block_platforms_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_4_partitioner), intent(inout) :: part_ctl
!
!
      part_ctl%block_name = hd_block
      call init_platforms_labels(hd_platform, part_ctl%part_plt)
      call init_platforms_labels(hd_org_data, part_ctl%single_plt)
      call init_FEM_mesh_ctl_label(hd_FEM_mesh, part_ctl%part_Fmesh)
      call init_FEM_sleeve_ctl_label(hd_FEM_sleeve, part_ctl%Fsleeve_c)
      call init_ctl_data_4_decomp(hd_decomp_ctl, part_ctl%part_mdl_c)
      call init_ctl_data_4_ele_ordeirng(hd_ele_ordering_ctl,            &
     &                                  part_ctl%p_order_c)
      call init_ctl_data_4_part_ghost(hd_part_ghost_ctl,                &
     &                                part_ctl%ghost_ctl)
!
      end subroutine init_part_control_data
!
! -----------------------------------------------------------------------
!
       subroutine read_part_control_data(hd_block, part_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_block_platforms_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_4_partitioner), intent(inout) :: part_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(part_ctl%flag_part_ctl) return
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_platforms(hd_platform,                        &
     &                              part_ctl%part_plt, c_buf)
        call read_control_platforms(hd_org_data,                        &
     &                              part_ctl%single_plt, c_buf)
!
        call read_FEM_mesh_control(hd_FEM_mesh,                         &
     &                             part_ctl%part_Fmesh, c_buf)
        call read_FEM_sleeve_control(hd_FEM_sleeve,                     &
     &                               part_ctl%Fsleeve_c, c_buf)
!
        call read_ctl_data_4_decomp(hd_decomp_ctl,                      &
     &                              part_ctl%part_mdl_c, c_buf)
        call read_ctl_data_4_ele_ordeirng(hd_ele_ordering_ctl,          &
     &                                    part_ctl%p_order_c, c_buf)
        call read_ctl_data_4_part_ghost(hd_part_ghost_ctl,              &
     &                                  part_ctl%ghost_ctl, c_buf)
      end do
      part_ctl%flag_part_ctl = .TRUE.
!
      end subroutine read_part_control_data
!
! -----------------------------------------------------------------------
!
      end module t_control_data_4_part

