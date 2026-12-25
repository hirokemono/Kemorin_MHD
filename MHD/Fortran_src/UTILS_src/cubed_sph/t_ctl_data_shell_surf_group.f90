!>@file   t_ctl_data_shell_surf_group.f90
!!        module t_ctl_data_shell_surf_group
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2006
!!
!>@brief  Control block for cubed sphere construction
!!
!!@verbatim
!!      subroutine dealloc_ctl_surf_bc_4_shell(csph_sgrp_c)
!!      subroutine init_ctl_surf_bc_4_shell(hd_block, csph_sgrp_c)
!!      subroutine read_ctl_surf_bc_4_shell(hd_block, csph_sgrp_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_sf_grp_ctl), intent(inout) :: csph_sgrp_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_ctl_surf_bc_4_shell(csph_sgrp_c, c_buf)
!!        type(cubed_sph_sf_grp_ctl), intent(in) :: csph_sgrp_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_shell_surf_group
!
      use m_precision
      use m_constants
!
      use skip_comment_f
      use t_read_control_elements
      use t_control_array_charaint
!
      implicit none
!
!
!>       Structure for surface group
      type cubed_sph_sf_grp_ctl
        character(len = kchara) :: block_name = 'surface_group_ctl'
!
!>       Structure for surface group name and stack
!!@n      surf_grp_name_ctl%num:    Number of surface group
!!@n      surf_grp_name_ctl%c_tbl:  surface group name
!!@n      surf_grp_name_ctl%ivec:   Stack for each surface group
        type(ctl_array_ci) :: surf_grp_name_ctl
!>       Structure for node group name and stack
!!@n      surf_grp_layer_ctl%num:  Number of total layers
!!                                for element group
!!@n      surf_grp_layer_ctl%c_tbl: List of surface type name
!!@n      surf_grp_layer_ctl%ivec: List of radial layer
        type(ctl_array_ci) :: surf_grp_layer_ctl
!
        logical :: flag_surf_grp_def = .FALSE.
      end type cubed_sph_sf_grp_ctl
!
      character(len=kchara), parameter, private                         &
     &             :: hd_num_sf_grp =   'surf_grp_name_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_num_sf_layer = 'surf_layer_id_ctl'
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_ctl_surf_bc_4_shell(csph_sgrp_c)
!
      type(cubed_sph_sf_grp_ctl), intent(inout) :: csph_sgrp_c
!
!
      call dealloc_control_array_c_i(csph_sgrp_c%surf_grp_layer_ctl)
      call dealloc_control_array_c_i(csph_sgrp_c%surf_grp_name_ctl)
!
      end subroutine dealloc_ctl_surf_bc_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine init_ctl_surf_bc_4_shell(hd_block, csph_sgrp_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cubed_sph_sf_grp_ctl), intent(inout) :: csph_sgrp_c
!
!
      csph_sgrp_c%block_name = hd_block
      call init_c_i_array_label(hd_num_sf_grp,                          &
     &                          csph_sgrp_c%surf_grp_name_ctl)
      call init_c_i_array_label(hd_num_sf_layer,                        &
     &                          csph_sgrp_c%surf_grp_layer_ctl)
!
      end subroutine init_ctl_surf_bc_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_surf_bc_4_shell(hd_block, csph_sgrp_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cubed_sph_sf_grp_ctl), intent(inout) :: csph_sgrp_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(csph_sgrp_c%flag_surf_grp_def) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c_i(c_buf%id_file, hd_num_sf_grp,       &
     &                           csph_sgrp_c%surf_grp_name_ctl, c_buf)
        call read_control_array_c_i(c_buf%id_file, hd_num_sf_layer,     &
     &                           csph_sgrp_c%surf_grp_layer_ctl, c_buf)
      end do
      csph_sgrp_c%flag_surf_grp_def = .TRUE.
!
      end subroutine read_ctl_surf_bc_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine write_ctl_surf_bc_4_shell(csph_sgrp_c, c_buf)
!
      use write_control_elements
!
      type(cubed_sph_sf_grp_ctl), intent(in) :: csph_sgrp_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(csph_sgrp_c%flag_surf_grp_def .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       csph_sgrp_c%block_name)
      call write_control_array_c_i(c_buf%id_file, c_buf%level,          &
     &                             csph_sgrp_c%surf_grp_name_ctl)
      call write_control_array_c_i(c_buf%id_file, c_buf%level,          &
     &                             csph_sgrp_c%surf_grp_layer_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      csph_sgrp_c%block_name)
!
      end subroutine write_ctl_surf_bc_4_shell
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_shell_surf_group
