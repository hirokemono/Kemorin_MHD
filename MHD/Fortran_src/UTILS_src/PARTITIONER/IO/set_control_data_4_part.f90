!>@file   set_control_data_4_part.f90
!!@brief  module set_control_data_4_part
!!
!!@author H. Matsui
!!@date Programmed on Oct., 2005
!
!>@brief  Set parameters for partitioning
!!
!!@verbatim
!!      subroutine s_set_control_data_4_part(part_ctl,                  &
!!     &                                     comm_part, part_p)
!!        type(control_data_4_partitioner), intent(in) :: part_ctl
!!        type(partitioner_comm_tables), intent(inout) :: comm_part
!!        type(ctl_param_partitioner), intent(inout) :: part_p
!!        type(sleeve_extension_param), intent(inout) :: sleeve_exp_p
!!      subroutine set_FEM_mesh_ctl_4_part                              &
!!     &         (part_Fmesh, comm_part, part_p)
!!        type(FEM_mesh_control), intent(in) :: part_Fmesh
!!        type(partitioner_comm_tables), intent(inout) :: comm_part
!!        type(ctl_param_partitioner), intent(inout) :: part_p
!!@endverbatim
!
      module set_control_data_4_part
!
      use m_precision
      use m_constants
!
      use t_ctl_param_partitioner
!
      implicit none
!
      private :: set_partition_method
!
      private :: set_ctl_ele_ordering_4_part
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine s_set_control_data_4_part(part_ctl,                    &
     &                                     comm_part, part_p)
!
      use calypso_mpi
      use t_control_data_4_part
      use t_partitioner_comm_table
      use m_default_file_prefix
!
      use m_file_format_switch
      use set_control_platform_item
      use set_control_platform_data
      use set_control_partition_model
!
      type(control_data_4_partitioner), intent(in) :: part_ctl
!
      type(partitioner_comm_tables), intent(inout) :: comm_part
      type(ctl_param_partitioner), intent(inout) :: part_p
!
      integer(kind = kint) :: i
!
!
      call turn_off_debug_flag_by_ctl(0, part_ctl%part_plt)
      call set_control_parallel_mesh(part_ctl%part_plt,                 &
     &                               part_p%distribute_mesh_file)
!
!   set local data format
!
!
      if (part_ctl%single_plt%mesh_file_prefix%iflag .gt. 0) then
        part_p%global_mesh_file%file_prefix                             &
     &      = part_ctl%single_plt%mesh_file_prefix%charavalue
      else
        write(*,*) 'Set original mesh data'
        stop
      end if
      part_p%global_mesh_file%iflag_format                              &
     &     = choose_file_format(part_ctl%single_plt%mesh_file_fmt_ctl)
!
      call set_ctl_ele_ordering_4_part(part_ctl%p_order_c, part_p)
!
      call set_partition_method(part_ctl%part_mdl_c%part_method_ctl,    &
     &                          part_ctl%ghost_ctl, part_p)
!
      call set_FEM_mesh_ctl_4_part(part_ctl%part_Fmesh,                 &
     &                             comm_part, part_p)
!
      if(part_ctl%Fsleeve_c%sleeve_level_ctl%iflag .gt. 0) then
        part_p%n_overlap = part_ctl%Fsleeve_c%sleeve_level_ctl%intvalue
      else
        part_p%n_overlap = 1
      end if
      if(part_p%n_overlap .lt. 1) part_p%n_overlap = 1
!
      write(*,*) 'iflag_memory_conserve',                               &
     &          comm_part%iflag_memory_conserve
      write(*,*) 'iflag_viewer_output', part_p%iflag_viewer_output
!
      call s_set_control_partition_model(part_ctl%part_mdl_c, part_p)
!
      end subroutine s_set_control_data_4_part
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine set_ctl_ele_ordering_4_part(p_order_c, part_p)
!
      use t_ctl_data_part_ordering
!
      type(part_ordering_control), intent(in) :: p_order_c
      type(ctl_param_partitioner), intent(inout) :: part_p
!
      integer(kind = kint) :: i
!
!
      part_p%nele_grp_ordering = 0
      if (p_order_c%ele_grp_ordering_ctl%icou .eq. 1) then
        part_p%nele_grp_ordering = p_order_c%ele_grp_ordering_ctl%num
!
        call alloc_ele_grp_ordering(part_p)
        do i = 1, part_p%nele_grp_ordering
          part_p%ele_grp_ordering(i)                                    &
     &       = p_order_c%ele_grp_ordering_ctl%c_tbl(i)
        end do
      end if
!
      end subroutine set_ctl_ele_ordering_4_part
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine set_FEM_mesh_ctl_4_part                                &
     &         (part_Fmesh, comm_part, part_p)
!
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_FEM_sleeve_size
      use t_control_array_character
      use t_control_array_integer
      use t_partitioner_comm_table
      use m_default_file_prefix
!
      use m_file_format_switch
      use skip_comment_f
!
      type(FEM_mesh_control), intent(in) :: part_Fmesh
      type(partitioner_comm_tables), intent(inout) :: comm_part
!
      type(ctl_param_partitioner), intent(inout) :: part_p
!
!
      comm_part%iflag_memory_conserve = 0
      if(part_Fmesh%memory_conservation_ctl%iflag .gt. 0                &
     &  .and. yes_flag(part_Fmesh%memory_conservation_ctl%charavalue)   &
     &   ) then
        comm_part%iflag_memory_conserve = 1
      end if
!
      part_p%iflag_viewer_output = 0
      if(part_Fmesh%FEM_viewer_output_switch%iflag .gt. 0               &
     &  .and. yes_flag(part_Fmesh%FEM_viewer_output_switch%charavalue)) &
        part_p%iflag_viewer_output = 1
!
      end subroutine set_FEM_mesh_ctl_4_part
!
! -----------------------------------------------------------------------
!
      subroutine set_partition_method(part_method_ctl,                  &
     &                                ghost_ctl, part_p)
!
      use t_ctl_data_part_ghost
      use t_control_array_character
      use skip_comment_f
!
      type(read_character_item), intent(in) :: part_method_ctl
      type(control_data_part_ghost), intent(in) :: ghost_ctl
!
      type(ctl_param_partitioner), intent(inout) :: part_p
!
!
      part_p%iflag_LIC_partition = 0
      if(ghost_ctl%new_part_method_ctl%iflag .gt. 0) then
        if(cmp_no_case(ghost_ctl%new_part_method_ctl%charavalue,'YES')) &
          part_p%iflag_LIC_partition = 1
      end if
      write(*,*) 'ifag_LIC_partition', part_p%iflag_LIC_partition

      part_p%iflag_new_ghost_cell = 0
      if(ghost_ctl%selective_ghost_ctl%iflag .gt. 0) then
        if(cmp_no_case(ghost_ctl%selective_ghost_ctl%charavalue,'YES')) &
          part_p%iflag_new_ghost_cell = 1
      end if
      write(*,*) 'iflag_new_ghost_cell', part_p%iflag_new_ghost_cell
!
      if (part_method_ctl%iflag .gt. 0) then
        if(     cmp_no_case(part_method_ctl%charavalue,'RCB_xyz')       &
     &     .or. cmp_no_case(part_method_ctl%charavalue,'RCB')) then
            part_p%NTYP_div = iPART_RCB_XYZ
!
        else if(cmp_no_case(part_method_ctl%charavalue,'RCB_sph')) then
            part_p%NTYP_div = iPART_RCB_SPH
!
        else if(cmp_no_case(part_method_ctl%charavalue,'ES')            &
     &     .or. cmp_no_case(part_method_ctl%charavalue,'ES_xyz')) then
            part_p%NTYP_div = iPART_EQ_XYZ
!
        else if(cmp_no_case(part_method_ctl%charavalue,'ES_vol')) then
            part_p%NTYP_div = iPART_EQV_XYZ
!
        else if(cmp_no_case(part_method_ctl%charavalue,'ES_sph')) then
            part_p%NTYP_div = iPART_EQ_SPH
!
        else if(cmp_no_case(part_method_ctl%charavalue,                 &
     &                      'ES_layered_sph')) then
            part_p%NTYP_div = iPART_LAYER_SPH
!
        else if( cmp_no_case(part_method_ctl%charavalue,                &
     &                       'MeTiS_input')) then
            part_p%NTYP_div = iPART_GEN_MeTiS
!
        else if( cmp_no_case(part_method_ctl%charavalue,                &
     &                       'MeTiS_RSB')) then
            part_p%NTYP_div = iPART_MeTiS_RSB
!
        else if( cmp_no_case(part_method_ctl%charavalue, 'Cubed_sph')   &
     &      .or. cmp_no_case(part_method_ctl%charavalue,                &
     &                      'Cubed_sphere')) then
            part_p%NTYP_div = iPART_CUBED_SPHERE
!
        else if( cmp_no_case(part_method_ctl%charavalue, 'finer_mesh')  &
     &      .or. cmp_no_case(part_method_ctl%charavalue,                &
     &                       'Divide_by_finer_mesh') ) then
            part_p%NTYP_div = iPART_FINE_MESH_TBL
!
        else if( cmp_no_case(part_method_ctl%charavalue, 'Decomp_data') &
     &      .or. cmp_no_case(part_method_ctl%charavalue,                &
     &                       'decomposit_data')) then
            part_p%NTYP_div = iPART_FINE_MESH_TBL
        end if
!
        write (*,'(/," *********************************")')
        write (*,'(  " ||                             ||")')
        write (*,'(  " || GeoFEM Partitioner Ver.x.00 ||")')
        write (*,'(  " ||                  by Kemorin ||")')
        write (*,'(  " ||                             ||")')
        write (*,'(  " *********************************")')
        write (*,*) ' '
        write (*,'(/,"# PARTITIONING METHOD")')
        write (*,'(  "  RCB                                (1)")')
        write (*,'(  "  RCB(spherical corrdinate)          (2)")')
        write (*,'(  "  MeTiS/RSB                          (3)")')
        write (*,'(  "  generate MeTiS/RSB INPUT           (4)")')
        write (*,'(  "  Divide on sphere[cube base]        (5)")')
        write (*,'(  "  Divide by refereing finer grid     (6)")')
        write (*,'(  "  Divide using decomposition data    (7)")')
        write (*,'(  "  Divide equality with xyz direction (8)")')
        write (*,'(  "  Divide equality with rtp direction (9)")')
        write(*,*) 'decomposition code:', part_p%NTYP_div
!
      else
        write(*,*) 'Set partitioning method'
        stop
      end if
!
      end subroutine set_partition_method
!
! -----------------------------------------------------------------------
!
      end module set_control_data_4_part
