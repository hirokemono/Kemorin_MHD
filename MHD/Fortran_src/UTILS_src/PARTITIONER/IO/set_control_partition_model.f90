!>@file   set_control_partition_model.f90
!!@brief  module set_control_partition_model
!!
!!@author H. Matsui
!!@date Programmed on Oct., 2005
!
!>@brief  Set parameters for partitioning
!!
!!@verbatim
!!      subroutine s_set_control_partition_model(part_mdl_c, part_p)
!!        type(patrition_model_control), intent(in) :: part_mdl_c
!!        type(ctl_param_partitioner), intent(inout) :: part_p
!!@endverbatim
!
      module set_control_partition_model
!
      use m_precision
      use m_constants
!
      use t_ctl_param_partitioner
!
      implicit none
!
      private :: set_control_XYZ_RCB, set_control_SPH_RCB
      private :: set_radial_layer_ctl_4_EQ_SPH
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine s_set_control_partition_model(part_mdl_c, part_p)
!
      use calypso_mpi
      use t_ctl_data_patrition_model
      use t_partitioner_comm_table
      use m_default_file_prefix
      use m_file_format_switch
!
      use set_control_platform_item
      use set_num_domain_each_dir
!
      type(patrition_model_control), intent(in) :: part_mdl_c
!
      type(ctl_param_partitioner), intent(inout) :: part_p
!
!
      if(part_p%NTYP_div .eq. iPART_RCB_XYZ) then
        call set_control_XYZ_RCB(part_mdl_c%RCB_dir_ctl, part_p)
      else if(part_p%NTYP_div .eq. iPART_RCB_SPH) then
        call set_control_SPH_RCB(part_mdl_c%RCB_dir_ctl, part_p)
!
      else if (part_p%NTYP_div .eq. iPART_EQ_XYZ                        &
     &    .or. part_p%NTYP_div .eq. iPART_EQV_XYZ) then
        call set_control_EQ_XYZ(part_mdl_c%ndomain_section_ctl,         &
     &                          part_p%num_domain, part_p%ndivide_eb)
      else if (part_p%NTYP_div.eq.iPART_CUBED_SPHERE                    &
     &    .or. part_p%NTYP_div.eq.iPART_EQ_SPH                          &
     &    .or. part_p%NTYP_div.eq.iPART_LAYER_SPH) then
        call set_control_EQ_SPH(part_mdl_c%ndomain_section_ctl,         &
     &                          part_p%num_domain, part_p%ndivide_eb)
        call set_radial_layer_ctl_4_EQ_SPH                              &
     &     (part_mdl_c%ele_grp_layering_ctl,                            &
     &      part_mdl_c%sphere_file_name_ctl, part_p)
!
      else if (part_p%NTYP_div .eq. iPART_DECMP_MESH_TBL                &
     &    .or. part_p%NTYP_div .eq. iPART_FINE_MESH_TBL) then
        if (part_mdl_c%domain_group_file_ctl%iflag .eq. 1) then
          part_p%fname_subdomain                                        &
     &        = part_mdl_c%domain_group_file_ctl%charavalue
      else
        write(*,*) 'set domain table file name'
        stop
      end if
!
      if(part_p%NTYP_div .eq. iPART_FINE_MESH_TBL) then
        if (part_mdl_c%itp_tbl_head_ctl%iflag .eq. 1) then
          part_p%itp_file_IO%file_prefix                                &
     &          = part_mdl_c%itp_tbl_head_ctl%charavalue
        else
          write(*,*) 'set interpolate file name'
          stop
        end if
!
        call set_control_file_def(def_finer_mesh,                       &
     &                            part_mdl_c%finer_mesh_head_ctl,       &
     &                            part_mdl_c%finer_mesh_fmt_ctl,        &
     &                            part_p%finer_mesh_file)
!
        part_p%itp_file_IO%iflag_format                                 &
     &       = choose_file_format(part_mdl_c%itp_tbl_format_ctl)
      end if
!
      else if(part_p%NTYP_div .eq. iPART_MeTiS_RSB) then
        if (part_mdl_c%metis_domain_file_ctl%iflag .eq. 1) then
          part_p%metis_sdom_name                                        &
     &           = part_mdl_c%metis_domain_file_ctl%charavalue
        else
          write(*,*) 'set MeTiS input file name'
          stop
        end if
!
      else if (iPART_GEN_MeTiS .eq. iPART_GEN_MeTiS) then
        if (part_mdl_c%metis_input_file_ctl%iflag .eq. 1) then
          part_p%metis_file_name                                        &
     &           = part_mdl_c%metis_input_file_ctl%charavalue
        else
          write(*,*) 'set MeTiS domain file name'
          stop
        end if
!
        write(*,'(/,"generate MeTiS/RSB input")')
        write(*,'(/,"*** MeTiS/RSB input  ", a)')                       &
     &       part_p%metis_file_name
      end if
!
      end subroutine s_set_control_partition_model
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine set_control_XYZ_RCB(RCB_dir_ctl, part_p)
!
      use t_control_array_charaint
      use skip_comment_f
!
      type(ctl_array_ci), intent(in) :: RCB_dir_ctl
      type(ctl_param_partitioner), intent(inout) :: part_p
!
      integer(kind = kint) :: i, icou
!
!
        part_p%NPOWER_rcb = RCB_dir_ctl%num
        call alloc_rcb_directions(part_p)
        part_p%ndiv_rcb(1:part_p%NPOWER_rcb) = 2
!
        icou = 0
        do i = 1, RCB_dir_ctl%num
          if     (cmp_no_case(RCB_dir_ctl%c_tbl(i), 'X')) then
            icou = icou + 1
            part_p%idir_rcb(icou) = 1
          else if(cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Y')) then
            icou = icou + 1
            part_p%idir_rcb(icou) = 2
          else if(cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Z')) then
            icou = icou + 1
            part_p%idir_rcb(icou) = 3
          end if
!
          if(RCB_dir_ctl%ivec(i) .le. 0) then
            part_p%ndiv_rcb(icou) = 2
          else
            part_p%ndiv_rcb(icou) = RCB_dir_ctl%ivec(i)
          end if
        end do
        if (icou .lt. part_p%NPOWER_rcb) then
          write(*,*) 'Set correct direction'
          stop
        end if
!
      part_p%num_domain = 1
      do i = 1, part_p%NPOWER_rcb
        part_p%num_domain = part_p%num_domain * part_p%ndiv_rcb(i)
      end do
!
      end subroutine set_control_XYZ_RCB
!
! -----------------------------------------------------------------------
!
      subroutine set_control_SPH_RCB(RCB_dir_ctl, part_p)
!
      use t_control_array_charaint
      use skip_comment_f
!
      type(ctl_array_ci), intent(in) :: RCB_dir_ctl
      type(ctl_param_partitioner), intent(inout) :: part_p
!
      integer(kind = kint) :: i, icou
!
!
        part_p%NPOWER_rcb = RCB_dir_ctl%num
        call alloc_rcb_directions(part_p)
        part_p%ndiv_rcb(1:part_p%NPOWER_rcb) = 2
!
        icou = 0
        do i = 1, RCB_dir_ctl%num
          if(      cmp_no_case(RCB_dir_ctl%c_tbl(i), 'R')               &
     &        .or. cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Radius')          &
     &        .or. cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Radial')) then
            icou = icou + 1
            part_p%idir_rcb(icou) = 1
!
          else if( cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Meridional')      &
     &        .or. cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Theta')           &
     &        .or. cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Elevation')) then
            icou = icou + 1
            part_p%idir_rcb(icou) = 2
!
          else if( cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Longitudinal')    &
     &        .or. cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Phi')             &
     &        .or. cmp_no_case(RCB_dir_ctl%c_tbl(i), 'Azimuth')) then
            icou = icou + 1
            part_p%idir_rcb(icou) = 3
          end if
!
          if(RCB_dir_ctl%ivec(i) .le. 0) then
            part_p%ndiv_rcb(icou) = 2
          else
            part_p%ndiv_rcb(icou) = RCB_dir_ctl%ivec(i)
          end if
!
        end do
        if (icou .lt. part_p%NPOWER_rcb) then
          write(*,*) 'Set correct direction'
          stop
        end if
!
      part_p%num_domain = 1
      do i = 1, part_p%NPOWER_rcb
        part_p%num_domain = part_p%num_domain * part_p%ndiv_rcb(i)
      end do
!
        write(*,'(/,"### Spherical RECURSIVE COORDINATE BiSECTION")')
        write (*,*)  "number of level: ", part_p%NPOWER_rcb
        write (*,'(" Direction Code r:1, theta:2, phi:3")')
        write (*,*) part_p%idir_rcb(1:part_p%NPOWER_rcb)
        write (*,*) 'Number of decompositions'
        write (*,*) part_p%ndiv_rcb(1:part_p%NPOWER_rcb)
!
      end subroutine set_control_SPH_RCB
!
! -----------------------------------------------------------------------
!
      subroutine set_radial_layer_ctl_4_EQ_SPH                          &
     &         (ele_grp_layering_ctl, sphere_file_name_ctl, part_p)
!
      use t_control_array_character
      use skip_comment_f
!
      type(ctl_array_chara), intent(in) :: ele_grp_layering_ctl
      type(read_character_item), intent(in) :: sphere_file_name_ctl
!
      type(ctl_param_partitioner), intent(inout) :: part_p
!
      integer(kind = kint) :: i
!
!
      if(part_p%NTYP_div .eq. iPART_LAYER_SPH) then
        part_p%num_egrp_layer = ele_grp_layering_ctl%num
        call alloc_ele_grp_layer_name(part_p)
!
        do i = 1, part_p%num_egrp_layer
          part_p%grp_layer_name(i) = ele_grp_layering_ctl%c_tbl(i)
        end do
!
      else if(part_p%NTYP_div .eq. iPART_CUBED_SPHERE) then
        part_p%iflag_sphere_data = sphere_file_name_ctl%iflag
        if(part_p%iflag_sphere_data .eq. 1) then
          part_p%sphere_data_file_name                                  &
     &                = sphere_file_name_ctl%charavalue
          write(*,*) 'Sphere surface correction file: ',                &
     &              trim(part_p%sphere_data_file_name)
        else
          write(*,*) 'No Sphere surface correction file '
        end if
      end if
!
      end subroutine set_radial_layer_ctl_4_EQ_SPH
!
! -----------------------------------------------------------------------
!
      end module set_control_partition_model
