!>@file   t_ctl_data_cubed_sph_grps.f90
!!        module t_ctl_data_cubed_sph_grps
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2006
!!
!>@brief  Control block for cubed sphere configuration
!!
!!@verbatim
!!      subroutine dealloc_ctl_data_cube_sph_grps(cbs_grps_c)
!!        type(cubed_sph_groups_ctl), intent(inout) :: cbs_grps_c
!!      subroutine init_ctl_data_cube_sph_grps(hd_block, cbs_grps_c)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_groups_ctl), intent(inout) :: cbs_grps_c
!!      subroutine read_ctl_data_cube_sph_grps(hd_block,                &
!!     &                                       cbs_grps_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_groups_ctl), intent(inout) :: cbs_grps_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_ctl_data_cube_sph_grps(cbs_grps_c, c_buf)
!!        type(cubed_sph_groups_ctl), intent(in) :: cbs_grps_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_cubed_sph_grps
!
      use m_precision
      use m_constants
!
      use skip_comment_f
      use t_read_control_elements
      use t_control_array_integer
      use t_ctl_data_cubed_sph_group
      use t_ctl_data_shell_surf_group
!
      implicit none
!
!
      type cubed_sph_groups_ctl
        character(len = kchara) :: block_name = 'cubed_sphere_def'
!
!>        Inner core boundary layer
        type(read_integer_item) :: nlayer_ICB_ctl
!>        Outer core boundary layer
        type(read_integer_item) :: nlayer_CMB_ctl
!
!>        Structure for node group name and stack
        type(cubed_sph_group_ctl) :: csph_ngrp_c
!>        Structure for element group name and stack
        type(cubed_sph_group_ctl) :: csph_egrp_c
!>        Structure for surface group name and stack
        type(cubed_sph_sf_grp_ctl) :: csph_sgrp_c
!
        logical :: flag_cubed_sph_grp = .FALSE.
      end type cubed_sph_groups_ctl
!
      character(len=kchara), parameter, private                         &
     &             :: hd_nlayer_ICB = 'nlayer_ICB'
      character(len=kchara), parameter, private                         &
     &             :: hd_nlayer_CMB = 'nlayer_CMB'
!
      character(len=kchara), parameter, private                         &
     &             :: hd_node_grp_def = 'node_group_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_ele_grp_def =  'element_group_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_surf_grp_def = 'surface_group_ctl'
!
      integer(kind = kint), parameter, private                          &
     &             :: maxlen = max(len_trim(hd_nlayer_ICB),             &
     &                             len_trim(hd_nlayer_CMB))
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_cube_sph_grps(cbs_grps_c)
!
      type(cubed_sph_groups_ctl), intent(inout) :: cbs_grps_c
!
!
      call dealloc_ctl_data_cubed_sph_grp(cbs_grps_c%csph_ngrp_c)
      call dealloc_ctl_data_cubed_sph_grp(cbs_grps_c%csph_egrp_c)
      call dealloc_ctl_surf_bc_4_shell(cbs_grps_c%csph_sgrp_c)
!
      cbs_grps_c%nlayer_ICB_ctl%iflag = 0
      cbs_grps_c%nlayer_CMB_ctl%iflag = 0
!
      cbs_grps_c%flag_cubed_sph_grp = .FALSE.
!
      end subroutine dealloc_ctl_data_cube_sph_grps
!
!   --------------------------------------------------------------------
!
      subroutine init_ctl_data_cube_sph_grps(hd_block, cbs_grps_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cubed_sph_groups_ctl), intent(inout) :: cbs_grps_c
!
!
      cbs_grps_c%block_name = hd_block
      call init_ctl_node_bc_4_shell(hd_node_grp_def,                    &
     &                              cbs_grps_c%csph_ngrp_c)
      call init_ctl_ele_bc_4_shell(hd_ele_grp_def,                      &
     &                             cbs_grps_c%csph_egrp_c)
      call init_ctl_surf_bc_4_shell(hd_surf_grp_def,                    &
     &                              cbs_grps_c%csph_sgrp_c)
!
      call init_int_ctl_item_label(hd_nlayer_ICB,                       &
     &                             cbs_grps_c%nlayer_ICB_ctl)
      call init_int_ctl_item_label(hd_nlayer_CMB,                       &
     &                             cbs_grps_c%nlayer_CMB_ctl)
!
      end subroutine init_ctl_data_cube_sph_grps
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_data_cube_sph_grps(hd_block,                  &
     &                                       cbs_grps_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cubed_sph_groups_ctl), intent(inout) :: cbs_grps_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(cbs_grps_c%flag_cubed_sph_grp) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_ctl_node_bc_4_shell(hd_node_grp_def,                  &
     &                                cbs_grps_c%csph_ngrp_c, c_buf)
        call read_ctl_ele_bc_4_shell(hd_ele_grp_def,                    &
     &                               cbs_grps_c%csph_egrp_c, c_buf)
        call read_ctl_surf_bc_4_shell(hd_surf_grp_def,                  &
     &                                cbs_grps_c%csph_sgrp_c, c_buf)
!
        call read_integer_ctl_type(c_buf, hd_nlayer_ICB,                &
     &                             cbs_grps_c%nlayer_ICB_ctl)
        call read_integer_ctl_type(c_buf, hd_nlayer_CMB,                &
     &                             cbs_grps_c%nlayer_CMB_ctl)
      end do
      cbs_grps_c%flag_cubed_sph_grp = .TRUE.
!
      end subroutine read_ctl_data_cube_sph_grps
!
!   --------------------------------------------------------------------
!
      subroutine write_ctl_data_cube_sph_grps(cbs_grps_c, c_buf)
!
      use write_control_elements
!
      type(cubed_sph_groups_ctl), intent(in) :: cbs_grps_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(cbs_grps_c%flag_cubed_sph_grp .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       cbs_grps_c%block_name)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbs_grps_c%nlayer_ICB_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbs_grps_c%nlayer_CMB_ctl)
!
      call write_ctl_data_cubed_sph_group(cbs_grps_c%csph_ngrp_c,       &
     &                                    c_buf)
      call write_ctl_data_cubed_sph_group(cbs_grps_c%csph_egrp_c,       &
     &                                    c_buf)
      call write_ctl_surf_bc_4_shell(cbs_grps_c%csph_sgrp_c, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      cbs_grps_c%block_name)
!
      end subroutine write_ctl_data_cube_sph_grps
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_cubed_sph_grps
