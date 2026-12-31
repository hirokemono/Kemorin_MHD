!>@file   bcast_control_data_4_part.f90
!!@brief  module bcast_control_data_4_part
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2007
!
!>@brief  Control data for partitioner
!!
!!@verbatim
!!      subroutine bcast_part_control_data(part_ctl)
!!        type(control_data_4_partitioner), intent(inout) :: part_ctl
!!@endverbatim
!
      module bcast_control_data_4_part
!
      use m_precision
!
      use calypso_mpi
      use t_control_data_4_part
!
      private :: bcast_ctl_data_4_decomp
      private :: bcast_ctl_data_4_part_ghost
      private :: bcast_ctl_data_4_ele_ordeirng
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine bcast_part_control_data(part_ctl)
!
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_4_platform_ctl
      use bcast_ctl_data_vol_repart
      use transfer_to_long_integers
!
      type(control_data_4_partitioner), intent(inout) :: part_ctl
!
      call bcast_ctl_data_4_platform(part_ctl%part_plt)
      call bcast_ctl_data_4_platform(part_ctl%single_plt)
      call bcast_FEM_mesh_control(part_ctl%part_Fmesh)
      call bcast_FEM_sleeve_control(part_ctl%Fsleeve_c)
!
      call bcast_ctl_data_4_decomp(part_ctl%part_mdl_c)
      call bcast_ctl_data_4_part_ghost(part_ctl%ghost_ctl)
      call bcast_ctl_data_4_ele_ordeirng(part_ctl%p_order_c)
!
      call calypso_mpi_bcast_character(part_ctl%block_name,             &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical(part_ctl%flag_part_ctl, 0)
!
!
      end subroutine bcast_part_control_data
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine bcast_ctl_data_4_decomp(part_mdl_c)
!
      use t_ctl_data_patrition_model
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(patrition_model_control), intent(inout) :: part_mdl_c
!
      call bcast_ctl_type_c1(part_mdl_c%part_method_ctl)
!
      call bcast_ctl_array_ci(part_mdl_c%RCB_dir_ctl)
      call bcast_ctl_array_ci(part_mdl_c%ndomain_section_ctl)
      call bcast_ctl_array_c1(part_mdl_c%ele_grp_layering_ctl)
!
      call bcast_ctl_type_c1(part_mdl_c%sphere_file_name_ctl)
      call bcast_ctl_type_c1(part_mdl_c%metis_input_file_ctl)
      call bcast_ctl_type_c1(part_mdl_c%metis_domain_file_ctl)
      call bcast_ctl_type_c1(part_mdl_c%domain_group_file_ctl)
      call bcast_ctl_type_c1(part_mdl_c%finer_mesh_head_ctl)
      call bcast_ctl_type_c1(part_mdl_c%finer_mesh_fmt_ctl)
      call bcast_ctl_type_c1(part_mdl_c%itp_tbl_head_ctl)
      call bcast_ctl_type_c1(part_mdl_c%itp_tbl_format_ctl)
!
      call calypso_mpi_bcast_character(part_mdl_c%block_name,           &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical(part_mdl_c%flag_decomp_ctl, 0)
!
      end subroutine bcast_ctl_data_4_decomp
!
! -----------------------------------------------------------------------
!
      subroutine bcast_ctl_data_4_part_ghost(ghost_ctl)
!
      use t_ctl_data_part_ghost
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(control_data_part_ghost), intent(inout) :: ghost_ctl
!
      call bcast_ctl_type_c1(ghost_ctl%new_part_method_ctl)
      call bcast_ctl_type_c1(ghost_ctl%selective_ghost_ctl)
!
      call calypso_mpi_bcast_character(ghost_ctl%block_name,            &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (ghost_ctl%flag_part_ghost_ctl, 0)
!
      end subroutine bcast_ctl_data_4_part_ghost
!
! -----------------------------------------------------------------------
!
      subroutine bcast_ctl_data_4_ele_ordeirng(p_order_c)
!
      use t_ctl_data_part_ordering
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(part_ordering_control), intent(inout) :: p_order_c
!
!
      call bcast_ctl_array_c1(p_order_c%ele_grp_ordering_ctl)
!
      call calypso_mpi_bcast_character(p_order_c%block_name,            &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (p_order_c%flag_ele_ordering_ctl, 0)
!
      end subroutine bcast_ctl_data_4_ele_ordeirng
!
! -----------------------------------------------------------------------
!
      end module bcast_control_data_4_part
